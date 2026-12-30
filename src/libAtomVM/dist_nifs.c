/*
 * This file is part of AtomVM.
 *
 * Copyright 2024 Paul Guyot <pguyot@kallisys.net>
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *    http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 * SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
 */

/**
 * @file dist_nifs.c
 * @brief Implementation of distribution NIFs and resources
 */

#include "dist_nifs.h"

#include "context.h"
#include "defaultatoms.h"
#include "erl_nif.h"
#include "erl_nif_priv.h"
#include "external_term.h"
#include "globalcontext.h"
#include "list.h"
#include "memory.h"
#include "nifs.h"
#include "resources.h"
#include "synclist.h"
#include "term.h"
#include "utils.h"

enum
{
    OPERATION_LINK = 1,
    //  OPERATION_SEND = 2,
    //  OPERATION_EXIT = 3,
    //  OPERATION_UNLINK = 4,
    OPERATION_NODE_LINK = 5,
    OPERATION_REG_SEND = 6,
    OPERATION_GROUP_LEADER = 7,
    //  OPERATION_EXIT2 = 8,
    //  OPERATION_SEND_TT = 12,
    //  OPERATION_EXIT_TT = 13,
    OPERATION_REG_SEND_TT = 16,
    //  OPERATION_EXIT2_TT = 18,
    OPERATION_MONITOR_P = 19,
    OPERATION_DEMONITOR_P = 20,
    //  OPERATION_MONITOR_P_EXIT = 21,
    OPERATION_SEND_SENDER = 22,
    OPERATION_SEND_SENDER_TT = 23,
    OPERATION_PAYLOAD_EXIT = 24,
    OPERATION_PAYLOAD_EXIT_TT = 25,
    OPERATION_PAYLOAD_EXIT2 = 26,
    OPERATION_PAYLOAD_EXIT2_TT = 27,
    OPERATION_PAYLOAD_MONITOR_P_EXIT = 28,
    OPERATION_SPAWN_REQUEST = 29,
    OPERATION_SPAWN_REQUEST_TT = 30,
    OPERATION_SPAWN_REPLY = 31,
    OPERATION_SPAWN_REPLY_TT = 32,
    OPERATION_ALIAS_SEND = 33,
    OPERATION_ALIAS_SEND_TT = 34,
    OPERATION_UNLINK_ID = 35,
    OPERATION_UNLINK_ID_ACK = 36,
};

enum
{
    SPAWN_REPLY_FLAGS_LINK_CREATED = 1,
    SPAWN_REPLY_FLAGS_MONITOR_CREATED = 2,
};

struct DistributionPacket
{
    struct ListHead head;
    size_t size;
    uint8_t bytes[];
};

struct RemoteMonitor
{
    struct ListHead head;
    term target_proc; // atom or local pid
    uint8_t ref_len;
    uint32_t ref_words[5];
    uint32_t pid_number;
    uint32_t pid_serial;
    ErlNifMonitor process_monitor;
};

struct DistConnection
{
    struct ListHead head;
    uint64_t id; // unlike the address, never reused
    int node_atom_index;
    uint32_t node_creation;
    int32_t selecting_process_id;
    // INVALID_PROCESS_ID while net_kernel is connecting. The reference of enif_alloc_resource is only
    // released then, as net_kernel may drop its own references without connecting or aborting.
    int32_t connection_process_id;
    ErlNifMonitor connection_process_monitor; // monitors net_kernel until then
    struct SyncList remote_monitors;
    struct SyncList pending_packets;
};

static void dist_connection_dtor(ErlNifEnv *caller_env, void *obj)
{
    struct DistConnection *conn_obj = (struct DistConnection *) obj;
    // It was already removed from the list, that has a reference to its connections
    if (synclist_is_initialized(&conn_obj->remote_monitors)) {
        struct ListHead *remote_monitors = synclist_wrlock(&conn_obj->remote_monitors);
        struct ListHead *item;
        struct ListHead *tmp;
        MUTABLE_LIST_FOR_EACH (item, tmp, remote_monitors) {
            struct RemoteMonitor *remote_monitor = GET_LIST_ENTRY(item, struct RemoteMonitor, head);
            enif_demonitor_process(caller_env, conn_obj, &remote_monitor->process_monitor);
            list_remove(item);
            free(item);
        }
        synclist_unlock(&conn_obj->remote_monitors);
        synclist_destroy(&conn_obj->remote_monitors);
    }
    if (synclist_is_initialized(&conn_obj->pending_packets)) {
        struct ListHead *pending_packets = synclist_wrlock(&conn_obj->pending_packets);
        struct ListHead *item;
        struct ListHead *tmp;
        MUTABLE_LIST_FOR_EACH (item, tmp, pending_packets) {
            list_remove(item);
            free(item);
        }
        synclist_unlock(&conn_obj->pending_packets);
        synclist_destroy(&conn_obj->pending_packets);
    }
}

// Returns a pending connection that is not in the list yet and does not monitor a process
static struct DistConnection *dist_connection_new(int node_atom_index, GlobalContext *global)
{
    struct DistConnection *conn_obj = enif_alloc_resource(global->dist_connection_resource_type, sizeof(struct DistConnection));
    if (IS_NULL_PTR(conn_obj)) {
        return NULL;
    }
    // The destructor also runs if one of the lists cannot be initialized
    memset(conn_obj, 0, sizeof(struct DistConnection));
    list_init(&conn_obj->head);
    conn_obj->id = globalcontext_get_ref_ticks(global);
    conn_obj->node_atom_index = node_atom_index;
    conn_obj->node_creation = 0;
    conn_obj->selecting_process_id = INVALID_PROCESS_ID;
    conn_obj->connection_process_id = INVALID_PROCESS_ID;
    conn_obj->connection_process_monitor = (ErlNifMonitor){ 0 };
    if (UNLIKELY(!synclist_init(&conn_obj->remote_monitors))
        || UNLIKELY(!synclist_init(&conn_obj->pending_packets))) {
        enif_release_resource(conn_obj);
        return NULL;
    }
    return conn_obj;
}

static bool dist_connection_is_pending(const struct DistConnection *connection)
{
    return connection->connection_process_id == INVALID_PROCESS_ID;
}

// The creation of the node is not known until it is connected. As in OTP, signals are queued and
// the node ignores the ones for processes of a previous instance.
static bool dist_connection_may_reach(const struct DistConnection *connection, uint32_t node_creation)
{
    return dist_connection_is_pending(connection) || connection->node_creation == node_creation;
}

// Other nodes may still use pids of a previous instance of this node. As in OTP, these processes are
// handled as processes that terminated.
static bool dist_is_previous_instance_pid(term t, GlobalContext *global)
{
    // Pids of the current instance are decoded as local pids
    return term_is_external_pid(t) && term_get_external_node(t) == global->node_name;
}

static void dist_enqueue_message(term control_message, term payload, struct DistConnection *connection, GlobalContext *global)
{
    size_t control_message_size = 0; // some compilers including esp-idf 5.0.7 are not smart enough
    external_term_write_result_t serialize_result = external_term_compute_external_size(control_message, &control_message_size, global);
    if (LIKELY(serialize_result == ExternalTermWriteOk)) {
        size_t payload_size = 0;
        if (!term_is_invalid_term(payload)) {
            serialize_result = external_term_compute_external_size(payload, &payload_size, global);
        }
        if (LIKELY(serialize_result == ExternalTermWriteOk)) {
            struct DistributionPacket *packet = malloc(sizeof(struct DistributionPacket) + 1 + control_message_size + payload_size);
            if (LIKELY(packet != NULL)) {
                packet->size = 1 + control_message_size + payload_size;
                packet->bytes[0] = 112;
                external_term_serialize_term(control_message, &packet->bytes[1], global);
                if (!term_is_invalid_term(payload)) {
                    external_term_serialize_term(payload, &packet->bytes[1 + control_message_size], global);
                }
                // Use the lock on the list of pending packets to notify process
                struct ListHead *pending_packets = synclist_wrlock(&connection->pending_packets);
                list_append(pending_packets, &packet->head);
                int32_t selecting_process_id = connection->selecting_process_id;
                if (selecting_process_id != INVALID_PROCESS_ID) {
                    connection->selecting_process_id = INVALID_PROCESS_ID;
                }
                synclist_unlock(&connection->pending_packets);
                if (selecting_process_id != INVALID_PROCESS_ID) {
                    globalcontext_send_message(global, selecting_process_id, DIST_DATA_ATOM);
                }
            }
        }
    }
}

static void dist_enqueue_reg_send_message(int32_t local_process_id, term remote_process_name, term payload, struct DistConnection *connection, GlobalContext *global)
{
    BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(4), heap)
    term control_message = term_alloc_tuple(4, &heap);
    term_put_tuple_element(control_message, 0, term_from_int(OPERATION_REG_SEND));
    term_put_tuple_element(control_message, 1, term_from_local_process_id(local_process_id));
    term_put_tuple_element(control_message, 2, term_nil()); // unused
    term_put_tuple_element(control_message, 3, remote_process_name);

    dist_enqueue_message(control_message, payload, connection, global);
    END_WITH_STACK_HEAP(heap, global)
}

static void dist_enqueue_send_sender_message(int32_t local_process_id, term remote_process_id, term payload, struct DistConnection *connection, GlobalContext *global)
{
    BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(3), heap)
    term control_message = term_alloc_tuple(3, &heap);
    term_put_tuple_element(control_message, 0, term_from_int(OPERATION_SEND_SENDER));
    term_put_tuple_element(control_message, 1, term_from_local_process_id(local_process_id));
    term_put_tuple_element(control_message, 2, remote_process_id);

    dist_enqueue_message(control_message, payload, connection, global);
    END_WITH_STACK_HEAP(heap, global)
}

static void dist_enqueue_monitor_exit_message(struct RemoteMonitor *monitor, term reason, struct DistConnection *connection, GlobalContext *global)
{
    BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(4) + EXTERNAL_PID_SIZE + EXTERNAL_REF_SIZE(5), heap)
    term control_message = term_alloc_tuple(4, &heap);
    term_put_tuple_element(control_message, 0, term_from_int(OPERATION_PAYLOAD_MONITOR_P_EXIT));
    term_put_tuple_element(control_message, 1, monitor->target_proc);
    term external_pid = term_make_external_process_id(term_from_atom_index(connection->node_atom_index), monitor->pid_number, monitor->pid_serial, connection->node_creation, &heap);
    term_put_tuple_element(control_message, 2, external_pid);
    term external_ref = term_make_external_reference(term_from_atom_index(connection->node_atom_index), monitor->ref_len, monitor->ref_words, connection->node_creation, &heap);
    term_put_tuple_element(control_message, 3, external_ref);

    dist_enqueue_message(control_message, reason, connection, global);
    END_WITH_STACK_HEAP(heap, global)
}

static void dist_enqueue_exit_message(term from_pid, struct LinkRemoteMonitor *monitor, term reason, struct DistConnection *connection, GlobalContext *global)
{
    BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(3) + EXTERNAL_PID_SIZE, heap)
    term control_message = term_alloc_tuple(3, &heap);
    term_put_tuple_element(control_message, 0, term_from_int(OPERATION_PAYLOAD_EXIT));
    term_put_tuple_element(control_message, 1, from_pid);
    term external_pid = term_make_external_process_id(monitor->node, monitor->pid_number, monitor->pid_serial, monitor->creation, &heap);
    term_put_tuple_element(control_message, 2, external_pid);

    dist_enqueue_message(control_message, reason, connection, global);
    END_WITH_STACK_HEAP(heap, global)
}

static void dist_enqueue_exit2_message(int32_t local_process_id, term remote_process_id, term reason, struct DistConnection *connection, GlobalContext *global)
{
    BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(3), heap)
    term control_message = term_alloc_tuple(3, &heap);
    term_put_tuple_element(control_message, 0, term_from_int(OPERATION_PAYLOAD_EXIT2));
    term_put_tuple_element(control_message, 1, term_from_local_process_id(local_process_id));
    term_put_tuple_element(control_message, 2, remote_process_id);

    dist_enqueue_message(control_message, reason, connection, global);
    END_WITH_STACK_HEAP(heap, global)
}

static void dist_enqueue_link_message(term from_pid, term to_pid, struct DistConnection *connection, GlobalContext *global)
{
    BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(3), heap)
    term control_message = term_alloc_tuple(3, &heap);
    term_put_tuple_element(control_message, 0, term_from_int(OPERATION_LINK));
    term_put_tuple_element(control_message, 1, from_pid);
    term_put_tuple_element(control_message, 2, to_pid);

    dist_enqueue_message(control_message, term_invalid_term(), connection, global);
    END_WITH_STACK_HEAP(heap, global)
}

static void dist_enqueue_unlink_id_or_ack_message(int operation_id, uint64_t unlink_id, term from_pid, term to_pid, struct DistConnection *connection, GlobalContext *global)
{
    BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(4) + BOXED_INT64_SIZE, heap)
    term control_message = term_alloc_tuple(4, &heap);
    term_put_tuple_element(control_message, 0, term_from_int(operation_id));
    term_put_tuple_element(control_message, 1, term_make_maybe_boxed_int64(unlink_id, &heap));
    term_put_tuple_element(control_message, 2, from_pid);
    term_put_tuple_element(control_message, 3, to_pid);

    dist_enqueue_message(control_message, term_invalid_term(), connection, global);
    END_WITH_STACK_HEAP(heap, global)
}

// The resource may outlive the connection: remove it from the list so that it is not used anymore
// and that the node can be connected again. Must be called with the lock of the list. The caller
// must release the connection afterwards, as the list has a reference to it.
static void dist_connection_remove(struct DistConnection *conn_obj)
{
    list_remove(&conn_obj->head);
    list_init(&conn_obj->head);
}

// Must be called once the connection was removed, without the lock of the list.
static void dist_connection_break_links(struct DistConnection *conn_obj, GlobalContext *global)
{
    // Only a process can access its links: tell all of them
    struct ListHead *processes = synclist_rdlock(&global->processes_table);
    struct ListHead *item;
    LIST_FOR_EACH (item, processes) {
        Context *ctx = GET_LIST_ENTRY(item, Context, processes_table_head);
        // Ports have no module and no links to other nodes. They must be skipped even if their native
        // handler is not set yet, as they would be scheduled as processes.
        if (context_get_flags(ctx, Spawning) || ctx->saved_module != NULL) {
            mailbox_send_ref_signal(ctx, DistConnectionDownSignal, conn_obj->id);
        }
    }
    synclist_unlock(&global->processes_table);
}

static void dist_connection_down(ErlNifEnv *caller_env, void *obj, ErlNifPid *pid, ErlNifMonitor *mon)
{
    UNUSED(pid);
    UNUSED(mon);

    struct DistConnection *conn_obj = (struct DistConnection *) obj;

    // setnode/3 changes the monitor with this lock
    struct ListHead *dist_connections = synclist_wrlock(&caller_env->global->dist_connections);
    UNUSED(dist_connections);
    // It may already have been removed by erts_internal:abort_pending_connection/2
    bool is_lost = !list_is_empty(&conn_obj->head)
        && enif_compare_monitors(&conn_obj->connection_process_monitor, mon) == 0;
    if (is_lost) {
        dist_connection_remove(conn_obj);
    }
    synclist_unlock(&caller_env->global->dist_connections);

    if (is_lost) {
        dist_connection_break_links(conn_obj, caller_env->global);
        enif_release_resource(conn_obj);
    } else {
        struct ListHead *remote_monitors = synclist_wrlock(&conn_obj->remote_monitors);
        struct ListHead *item;
        LIST_FOR_EACH (item, remote_monitors) {
            struct RemoteMonitor *remote_monitor = GET_LIST_ENTRY(item, struct RemoteMonitor, head);
            if (enif_compare_monitors(&remote_monitor->process_monitor, mon) == 0) {
                // Found monitor.
                // We need to find out the exit reason. This function is called
                // from context_destroy. The process is no longer in the table
                // and cannot be found anymore. However, it is invoked from
                // caller_env which really is the destroyed process.
                term reason;
                if (erl_nif_env_is_context(caller_env)) {
                    Context *ctx = (Context *) caller_env;
                    reason = ctx->exit_reason;
                } else {
                    reason = UNDEFINED_ATOM;
                }
                dist_enqueue_monitor_exit_message(remote_monitor, reason, conn_obj, caller_env->global);
                list_remove(&remote_monitor->head);
                free(remote_monitor);
                break;
            }
        }
        synclist_unlock(&conn_obj->remote_monitors);
    }
}

const ErlNifResourceTypeInit dist_connection_resource_type_init = {
    .members = 3,
    .dtor = dist_connection_dtor,
    .stop = NULL,
    .down = dist_connection_down,
};

static term nif_erlang_setnode_3(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_atom);
    VALIDATE_VALUE(argv[1], term_is_local_pid_or_port);
    VALIDATE_VALUE(argv[2], term_is_tuple);
    if (UNLIKELY(term_get_tuple_arity(argv[2]) != 2)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    VALIDATE_VALUE(term_get_tuple_element(argv[2], 0), term_is_any_integer);
    VALIDATE_VALUE(term_get_tuple_element(argv[2], 1), term_is_any_integer);
    // Ignore flags for now
    uint32_t creation = term_maybe_unbox_int(term_get_tuple_element(argv[2], 1));
    int node_atom_index = term_to_atom_index(argv[0]);
    ErlNifPid connection_process_id = term_to_local_process_id(argv[1]);

    if (UNLIKELY(memory_ensure_free_opt(ctx, TERM_BOXED_REFERENCE_RESOURCE_SIZE, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }

    struct DistConnection *conn_obj = NULL;

    // Ensure we don't already know this node.
    struct ListHead *dist_connections = synclist_wrlock(&ctx->global->dist_connections);
    struct ListHead *item;
    LIST_FOR_EACH (item, dist_connections) {
        struct DistConnection *dist_connection = GET_LIST_ENTRY(item, struct DistConnection, head);
        if (dist_connection->node_atom_index == node_atom_index) {
            if (dist_connection_is_pending(dist_connection)) {
                conn_obj = dist_connection;
                break;
            } else if (dist_connection->node_creation == creation) {
                synclist_unlock(&ctx->global->dist_connections);
                RAISE_ERROR(BADARG_ATOM);
            }
        }
    }

    // Create a resource object
    bool allocated_resource = false;
    if (conn_obj == NULL) {
        conn_obj = dist_connection_new(node_atom_index, ctx->global);
        if (IS_NULL_PTR(conn_obj)) {
            synclist_unlock(&ctx->global->dist_connections);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        allocated_resource = true;
    }

    ErlNifEnv *env = erl_nif_env_from_context(ctx);
    ErlNifMonitor connection_process_monitor;
    if (UNLIKELY(enif_monitor_process(env, conn_obj, &connection_process_id, &connection_process_monitor) != 0)) {
        // A connection created for auto connect is still pending
        synclist_unlock(&ctx->global->dist_connections);
        if (allocated_resource) {
            enif_release_resource(conn_obj);
        }
        RAISE_ERROR(BADARG_ATOM);
    }

    if (allocated_resource) {
        list_prepend(dist_connections, &conn_obj->head);
    } else {
        // Finish initialization if connection was created for auto connect: stop monitoring net_kernel
        enif_demonitor_process(env, conn_obj, &conn_obj->connection_process_monitor);
    }
    conn_obj->node_creation = creation;
    conn_obj->connection_process_id = connection_process_id;
    conn_obj->connection_process_monitor = connection_process_monitor;
    // The list keeps the reference of enif_alloc_resource until the connection process terminates.
    // Otherwise, the connection could be destroyed just before, without breaking the links.
    term obj = term_from_resource(conn_obj, &ctx->heap);
    synclist_unlock(&ctx->global->dist_connections);

    return obj;
}

// Called by net_kernel when it failed to connect to a node. Returns false if the node was connected
// in the meantime.
static term nif_erts_internal_abort_pending_connection(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    VALIDATE_VALUE(argv[0], term_is_atom);
    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[1], ctx->global->dist_connection_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct DistConnection *conn_obj = (struct DistConnection *) rsrc_obj_ptr;
    if (UNLIKELY(conn_obj->node_atom_index != (int) term_to_atom_index(argv[0]))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    struct ListHead *dist_connections = synclist_wrlock(&ctx->global->dist_connections);
    UNUSED(dist_connections);
    bool is_current = !list_is_empty(&conn_obj->head);
    bool is_aborted = is_current && dist_connection_is_pending(conn_obj);
    if (is_aborted) {
        dist_connection_remove(conn_obj);
    }
    synclist_unlock(&ctx->global->dist_connections);

    if (is_aborted) {
        dist_connection_break_links(conn_obj, ctx->global);
        // Not in the destructor: net_kernel could run it while terminating, with the lock of the
        // processes table
        enif_demonitor_process(erl_nif_env_from_context(ctx), conn_obj, &conn_obj->connection_process_monitor);
        enif_release_resource(conn_obj);
    }

    return is_current && !is_aborted ? FALSE_ATOM : TRUE_ATOM;
}

static term nif_erlang_dist_ctrl_get_data_notification(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], ctx->global->dist_connection_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct DistConnection *conn_obj = (struct DistConnection *) rsrc_obj_ptr;

    struct ListHead *pending_packets = synclist_wrlock(&conn_obj->pending_packets);
    if (!list_is_empty(pending_packets)) {
        globalcontext_send_message(ctx->global, ctx->process_id, DIST_DATA_ATOM);
    } else {
        conn_obj->selecting_process_id = ctx->process_id;
    }
    synclist_unlock(&conn_obj->pending_packets);

    return OK_ATOM;
}

static term nif_erlang_dist_ctrl_get_data(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], ctx->global->dist_connection_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct DistConnection *conn_obj = (struct DistConnection *) rsrc_obj_ptr;

    term result;

    struct ListHead *pending_packets = synclist_wrlock(&conn_obj->pending_packets);
    if (list_is_empty(pending_packets)) {
        result = NONE_ATOM;
    } else {
        struct ListHead *first = list_first(pending_packets);
        struct DistributionPacket *packet = GET_LIST_ENTRY(first, struct DistributionPacket, head);
        if (UNLIKELY(memory_ensure_free_with_roots(ctx, term_binary_heap_size(packet->size), 1, argv, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
            synclist_unlock(&conn_obj->pending_packets);
            RAISE_ERROR(OUT_OF_MEMORY_ATOM);
        }
        result = term_from_literal_binary(packet->bytes, packet->size, &ctx->heap, ctx->global);
        list_remove(first);
        free(packet);
    }
    synclist_unlock(&conn_obj->pending_packets);

    return result;
}

term dist_monitor(struct DistConnection *conn_obj, term from_pid, term target_proc, term monitor_ref, Context *ctx)
{
    int target_process_id = 0;
    term target_process_pid = target_proc;
    if (term_is_atom(target_process_pid)) {
        target_process_pid = globalcontext_get_registered_process(ctx->global, term_to_atom_index(target_process_pid));
    }
    if (term_is_local_pid(target_process_pid)) {
        target_process_id = term_to_local_process_id(target_process_pid);
    } else if (UNLIKELY(!term_is_atom(target_proc) && !dist_is_previous_instance_pid(target_proc, ctx->global))) {
        // As in OTP, a name that is not registered or the name of a port is not an error: reply noproc
        RAISE_ERROR(BADARG_ATOM);
    }
    struct RemoteMonitor *monitor = malloc(sizeof(struct RemoteMonitor));
    if (IS_NULL_PTR(monitor)) {
        RAISE_ERROR(OUT_OF_MEMORY_ATOM);
    }
    monitor->target_proc = target_proc;
    monitor->pid_number = term_get_external_pid_process_id(from_pid);
    monitor->pid_serial = term_get_external_pid_serial(from_pid);
    monitor->ref_len = term_get_external_reference_len(monitor_ref);
    memcpy(monitor->ref_words, term_get_external_reference_words(monitor_ref), sizeof(uint32_t) * monitor->ref_len);
    if (target_process_id) {
        (void) synclist_rdlock(&ctx->global->dist_connections);
        uint64_t controller_ref_ticks = dist_connection_is_pending(conn_obj) ? 0 : conn_obj->connection_process_monitor.ref_ticks;
        synclist_unlock(&ctx->global->dist_connections);
        synclist_append(&conn_obj->remote_monitors, &monitor->head);
        ErlNifPid target_process_pid = target_process_id;
        if (UNLIKELY(resource_monitor_process(erl_nif_env_from_context(ctx), conn_obj, &target_process_pid, &monitor->process_monitor, controller_ref_ticks) != 0)) {
            synclist_remove(&conn_obj->remote_monitors, &monitor->head);
            dist_enqueue_monitor_exit_message(monitor, NOPROC_ATOM, conn_obj, ctx->global);
            free(monitor);
        }
    } else {
        dist_enqueue_monitor_exit_message(monitor, NOPROC_ATOM, conn_obj, ctx->global);
        free(monitor);
    }
    return OK_ATOM;
}

static term nif_erlang_dist_ctrl_put_data(Context *ctx, int argc, term argv[])
{
    UNUSED(argc);
    VALIDATE_VALUE(argv[1], term_is_binary);
    const uint8_t *data = (const uint8_t *) term_binary_data(argv[1]);
    size_t binary_len = term_binary_size(argv[1]);
    if (binary_len < 1 || data[0] != 112) {
        RAISE_ERROR(BADARG_ATOM);
    }

    void *rsrc_obj_ptr;
    if (UNLIKELY(!enif_get_resource(erl_nif_env_from_context(ctx), argv[0], ctx->global->dist_connection_resource_type, &rsrc_obj_ptr))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    struct DistConnection *conn_obj = (struct DistConnection *) rsrc_obj_ptr;

    size_t bytes_read = 0;
    ctx->exception_class = 0;
    ctx->exception_reason = term_invalid_term();
    term control = external_term_from_binary_with_roots(ctx, 1, 1, &bytes_read, 2, argv);
    if (UNLIKELY(term_is_invalid_term(control))) {
        if (ctx->exception_class != 0) {
            return term_invalid_term();
        }
        RAISE_ERROR(BADARG_ATOM);
    }

    if (UNLIKELY(!term_is_tuple(control))) {
        RAISE_ERROR(BADARG_ATOM);
    }
    size_t arity = term_get_tuple_arity(control);
    if (UNLIKELY(arity < 1)) {
        RAISE_ERROR(BADARG_ATOM);
    }
    term operation = term_get_tuple_element(control, 0);
    if (UNLIKELY(!term_is_integer(operation))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    switch (term_to_int(operation)) {
        case OPERATION_LINK: {
            if (UNLIKELY(arity != 3)) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term from_pid = term_get_tuple_element(control, 1);
            term to_pid = term_get_tuple_element(control, 2);
            const bool is_previous_instance = dist_is_previous_instance_pid(to_pid, ctx->global);
            if (UNLIKELY(!term_is_local_pid(to_pid) && !is_previous_instance)) {
                RAISE_ERROR(BADARG_ATOM);
            }
            struct Monitor *remote_link = monitor_link_new(from_pid);
            if (IS_NULL_PTR(remote_link)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            struct LinkRemoteMonitor *link = CONTAINER_OF(remote_link, struct LinkRemoteMonitor, monitor);
            link->connection_id = conn_obj->id;

            Context *target = is_previous_instance ? NULL : globalcontext_get_process_lock(ctx->global, term_to_local_process_id(to_pid));
            if (LIKELY(target)) {
                bool sent = mailbox_send_monitor_signal(target, MonitorSignal, remote_link);
                globalcontext_get_process_unlock(ctx->global, target);
                if (UNLIKELY(!sent)) {
                    monitor_destroy(remote_link);
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
            } else {
                dist_enqueue_exit_message(to_pid, link, NOPROC_ATOM, conn_obj, ctx->global);
                monitor_destroy(remote_link);
            }
            break;
        }
        case OPERATION_REG_SEND: {
            if (UNLIKELY(arity != 4)) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term to_name = term_get_tuple_element(control, 3);
            term target_process_pid = globalcontext_get_registered_process(ctx->global, term_to_atom_index(to_name));
            if (term_is_local_pid(target_process_pid)) {
                ctx->exception_class = 0;
                ctx->exception_reason = term_invalid_term();
                term payload = external_term_from_binary_with_roots(ctx, 1, 1 + bytes_read, &bytes_read, 2, argv);
                if (UNLIKELY(term_is_invalid_term(payload))) {
                    if (ctx->exception_class != 0) {
                        return term_invalid_term();
                    }
                    RAISE_ERROR(BADARG_ATOM);
                }
                globalcontext_send_message(ctx->global, term_to_local_process_id(target_process_pid), payload);
            }
            break;
        }
        case OPERATION_MONITOR_P: {
            if (UNLIKELY(arity != 4)) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term from_pid = term_get_tuple_element(control, 1);
            term target_proc = term_get_tuple_element(control, 2);
            term monitor_ref = term_get_tuple_element(control, 3);
            if (UNLIKELY(term_is_invalid_term(dist_monitor(conn_obj, from_pid, target_proc, monitor_ref, ctx)))) {
                return term_invalid_term();
            }

            break;
        }
        case OPERATION_DEMONITOR_P: {
            if (UNLIKELY(arity != 4)) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term target_proc = term_get_tuple_element(control, 2);
            term monitor_ref = term_get_tuple_element(control, 3);
            uint8_t ref_len = term_get_external_reference_len(monitor_ref);
            const uint32_t *ref_words = term_get_external_reference_words(monitor_ref);
            struct ListHead *remote_monitors = synclist_wrlock(&conn_obj->remote_monitors);
            struct ListHead *item;
            LIST_FOR_EACH (item, remote_monitors) {
                struct RemoteMonitor *remote_monitor = GET_LIST_ENTRY(item, struct RemoteMonitor, head);
                if (remote_monitor->target_proc == target_proc
                    && remote_monitor->ref_len == ref_len
                    && memcmp(remote_monitor->ref_words, ref_words, ref_len * sizeof(uint32_t)) == 0) {
                    enif_demonitor_process(erl_nif_env_from_context(ctx), conn_obj, &remote_monitor->process_monitor);
                    list_remove(item);
                    free(remote_monitor);
                    break;
                }
            }
            synclist_unlock(&conn_obj->remote_monitors);
            break;
        }
        case OPERATION_SEND_SENDER: {
            if (UNLIKELY(arity != 3)) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term target = term_get_tuple_element(control, 2);
            if (dist_is_previous_instance_pid(target, ctx->global)) {
                break;
            }
            if (UNLIKELY(!term_is_local_pid(target))) {
                RAISE_ERROR(BADARG_ATOM);
            }
            int target_process_id = term_to_local_process_id(target);
            ctx->exception_class = 0;
            ctx->exception_reason = term_invalid_term();
            term payload = external_term_from_binary_with_roots(ctx, 1, 1 + bytes_read, &bytes_read, 2, argv);
            if (UNLIKELY(term_is_invalid_term(payload))) {
                if (ctx->exception_class != 0) {
                    return term_invalid_term();
                }
                RAISE_ERROR(BADARG_ATOM);
            }
            globalcontext_send_message(ctx->global, target_process_id, payload);
            break;
        }
        case OPERATION_ALIAS_SEND:
        case OPERATION_ALIAS_SEND_TT: {
            // {DOP_ALIAS_SEND, FromPid, Alias} or {DOP_ALIAS_SEND_TT, FromPid, Alias, TraceToken},
            // followed by the message payload. The trace token is ignored.
            size_t expected_arity = (term_to_int(operation) == OPERATION_ALIAS_SEND) ? 3 : 4;
            if (UNLIKELY(arity != expected_arity)) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term roots[3];
            roots[0] = argv[0]; // dist handle
            roots[1] = argv[1];
            roots[2] = control;
            ctx->exception_class = 0;
            ctx->exception_reason = term_invalid_term();
            term payload = external_term_from_binary_with_roots(ctx, 1, 1 + bytes_read, &bytes_read, 3, roots);
            if (UNLIKELY(term_is_invalid_term(payload))) {
                if (ctx->exception_class != 0) {
                    return term_invalid_term();
                }
                RAISE_ERROR(BADARG_ATOM);
            }
            control = roots[2];
            term target = term_get_tuple_element(control, 2);
            if (LIKELY(term_is_process_reference(target))) {
                int32_t target_process_id = term_process_ref_to_process_id(target);
                globalcontext_send_message_to_alias(ctx->global, target_process_id, target, payload);
            }
            // A ref minted by a previous incarnation of this node is not an active alias here.
            // Drop the message instead of crashing the dist connection with badarg.
            break;
        }
        case OPERATION_SPAWN_REQUEST: {
            if (UNLIKELY(arity != 6)) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term roots[4];
            roots[0] = argv[0]; // dist handle, ensure it's not garbage collected until we return
            roots[1] = argv[1];
            roots[2] = control;
            ctx->exception_class = 0;
            ctx->exception_reason = term_invalid_term();
            roots[3] = external_term_from_binary_with_roots(ctx, 1, 1 + bytes_read, &bytes_read, 3, roots);
            if (UNLIKELY(term_is_invalid_term(roots[3]))) {
                if (ctx->exception_class != 0) {
                    return term_invalid_term();
                }
                RAISE_ERROR(BADARG_ATOM);
            }
            if (UNLIKELY(memory_ensure_free_with_roots(ctx, LIST_SIZE(1, TUPLE_SIZE(2) + TUPLE_SIZE(5)), 4, roots, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            control = roots[2];
            term arglist = roots[3];
            term mfa = term_get_tuple_element(control, 4);
            if (UNLIKELY(!term_is_tuple(mfa) || term_get_tuple_arity(mfa) != 3)) {
                RAISE_ERROR(BADARG_ATOM);
            }
            if (UNLIKELY(!term_is_list(arglist))) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term reqid = term_get_tuple_element(control, 1);
            term from = term_get_tuple_element(control, 2);
            if (UNLIKELY(!term_is_pid(from))) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term groupleader = term_get_tuple_element(control, 3);
            if (UNLIKELY(!term_is_pid(groupleader))) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term options = term_get_tuple_element(control, 5);

            term request_tuple = term_alloc_tuple(5, &ctx->heap);
            term_put_tuple_element(request_tuple, 0, roots[0]);
            term_put_tuple_element(request_tuple, 1, reqid);
            term_put_tuple_element(request_tuple, 2, from);
            term_put_tuple_element(request_tuple, 3, groupleader);
            term_put_tuple_element(request_tuple, 4, options);
            term request_opt = term_alloc_tuple(2, &ctx->heap);
            term_put_tuple_element(request_opt, 0, REQUEST_ATOM);
            term_put_tuple_element(request_opt, 1, request_tuple);
            term spawn_opts = term_list_prepend(request_opt, term_nil(), &ctx->heap);

            // reuse roots for args
            roots[0] = term_get_tuple_element(mfa, 0);
            roots[1] = term_get_tuple_element(mfa, 1);
            roots[2] = arglist;
            roots[3] = spawn_opts;
            if (UNLIKELY(term_is_invalid_term(nif_erlang_spawn_opt(ctx, 4, roots)))) {
                return term_invalid_term();
            }
            break;
        }
        case OPERATION_PAYLOAD_EXIT:
        case OPERATION_PAYLOAD_EXIT2: {
            if (UNLIKELY(arity != 3)) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term roots[4];
            roots[0] = argv[0]; // dist handle, ensure it's not garbage collected until we return
            roots[1] = argv[1];
            roots[2] = control;
            ctx->exception_class = 0;
            ctx->exception_reason = term_invalid_term();
            roots[3] = external_term_from_binary_with_roots(ctx, 1, 1 + bytes_read, &bytes_read, 3, roots);
            if (UNLIKELY(term_is_invalid_term(roots[3]))) {
                if (ctx->exception_class != 0) {
                    return term_invalid_term();
                }
                RAISE_ERROR(BADARG_ATOM);
            }
            if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(3), 4, roots, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                RAISE_ERROR(OUT_OF_MEMORY_ATOM);
            }
            control = roots[2];
            term from_pid = term_get_tuple_element(control, 1);
            term to_pid = term_get_tuple_element(control, 2);
            if (dist_is_previous_instance_pid(to_pid, ctx->global)) {
                break;
            }
            if (UNLIKELY(!term_is_local_pid(to_pid))) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term payload = roots[3];
            Context *target = globalcontext_get_process_lock(ctx->global, term_to_local_process_id(to_pid));
            if (LIKELY(target)) {
                // Unlike the exit of a linked process, exit/2 does not require a link and kill cannot be
                // trapped. The rules are the same as in nif_erlang_exit.
                const bool is_exit2 = term_to_int(operation) == OPERATION_PAYLOAD_EXIT2;
                if (is_exit2 && payload == KILL_ATOM) {
                    mailbox_send_term_signal(target, KillSignal, KILLED_ATOM);
                } else if (is_exit2 && !target->trap_exit) {
                    if (payload != NORMAL_ATOM) {
                        mailbox_send_term_signal(target, KillSignal, payload);
                    }
                } else {
                    term info_tuple = term_alloc_tuple(3, &ctx->heap);
                    term_put_tuple_element(info_tuple, 0, EXIT_ATOM);
                    term_put_tuple_element(info_tuple, 1, from_pid);
                    term_put_tuple_element(info_tuple, 2, payload);
                    if (is_exit2) {
                        mailbox_send(target, info_tuple);
                    } else {
                        mailbox_send_term_signal(target, LinkExitSignal, info_tuple);
                    }
                }
            }
            globalcontext_get_process_unlock(ctx->global, target);
            break;
        }
        case OPERATION_UNLINK_ID:
        case OPERATION_UNLINK_ID_ACK: {
            if (UNLIKELY(arity != 4)) {
                RAISE_ERROR(BADARG_ATOM);
            }
            term to_pid = term_get_tuple_element(control, 3);
            if (dist_is_previous_instance_pid(to_pid, ctx->global)) {
                break;
            }
            if (UNLIKELY(!term_is_local_pid(to_pid))) {
                RAISE_ERROR(BADARG_ATOM);
            }
            Context *target = globalcontext_get_process_lock(ctx->global, term_to_local_process_id(to_pid));
            if (LIKELY(target)) {
                term roots[3];
                roots[0] = argv[0];
                roots[1] = argv[1]; // dist handle, ensure it's not garbage collected until we return
                roots[2] = control;
                if (UNLIKELY(memory_ensure_free_with_roots(ctx, TUPLE_SIZE(2), 3, roots, MEMORY_CAN_SHRINK) != MEMORY_GC_OK)) {
                    globalcontext_get_process_unlock(ctx->global, target);
                    RAISE_ERROR(OUT_OF_MEMORY_ATOM);
                }
                control = roots[2];
                term signal_tuple = term_alloc_tuple(2, &ctx->heap);
                term_put_tuple_element(signal_tuple, 0, term_get_tuple_element(control, 1));
                term_put_tuple_element(signal_tuple, 1, term_get_tuple_element(control, 2));
                mailbox_send_term_signal(target, term_to_int(operation) == OPERATION_UNLINK_ID ? UnlinkRemoteIDSignal : UnlinkRemoteIDAckSignal, signal_tuple);
                globalcontext_get_process_unlock(ctx->global, target);
            }
            break;
        }
        default:
            printf("Unknown distribution protocol operation id %d\n", (int) term_to_int(operation));
            RAISE_ERROR(BADARG_ATOM);
    }

    return OK_ATOM;
}

// Returns the pid of net_kernel, or the reason of the error as an atom: noproc if net_kernel is not
// running, or out_of_memory.
static term dist_get_net_kernel_and_create_connection(struct DistConnection **conn_obj, int node_atom_index, struct ListHead *dist_connections, Context *ctx)
{
    // Ensure net_kernel process can be found to autoconnect
    term net_kernel_proc = globalcontext_get_registered_process(ctx->global, NET_KERNEL_ATOM_INDEX);
    if (UNLIKELY(!term_is_local_pid(net_kernel_proc))) {
        return NOPROC_ATOM;
    }

    // Create a resource object
    struct DistConnection *new_conn_obj = dist_connection_new(node_atom_index, ctx->global);
    if (IS_NULL_PTR(new_conn_obj)) {
        return OUT_OF_MEMORY_ATOM;
    }

    // The attempt also fails if net_kernel terminates
    ErlNifPid net_kernel_pid = term_to_local_process_id(net_kernel_proc);
    if (UNLIKELY(enif_monitor_process(erl_nif_env_from_context(ctx), new_conn_obj, &net_kernel_pid, &new_conn_obj->connection_process_monitor) != 0)) {
        enif_release_resource(new_conn_obj);
        return NOPROC_ATOM;
    }
    list_prepend(dist_connections, &new_conn_obj->head);
    // The attempt can fail as soon as the list is unlocked: dist_net_kernel_send_connect releases this
    enif_keep_resource(new_conn_obj);
    *conn_obj = new_conn_obj;

    return net_kernel_proc;
}

static void dist_net_kernel_send_connect(term net_kernel_proc, struct DistConnection *new_conn_obj, int node_atom_index, Context *ctx)
{
    BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(3) + TERM_BOXED_REFERENCE_RESOURCE_SIZE, heap)
    term autoconnect_message = term_alloc_tuple(3, &heap);
    term_put_tuple_element(autoconnect_message, 0, CONNECT_ATOM);
    term_put_tuple_element(autoconnect_message, 1, term_from_atom_index(node_atom_index));
    term obj = term_from_resource(new_conn_obj, &heap);
    enif_release_resource(new_conn_obj); // release after enif_keep_resource
    term_put_tuple_element(autoconnect_message, 2, obj);

    globalcontext_send_message(ctx->global, term_to_local_process_id(net_kernel_proc), autoconnect_message);
    END_WITH_STACK_HEAP(heap, ctx->global)
}

term dist_send_message(term target, term payload, Context *ctx)
{
    if (UNLIKELY(!term_is_external_pid(target) && !term_is_tuple(target))) {
        RAISE_ERROR(BADARG_ATOM);
    }

    int node_atom_index;
    uint32_t node_creation = 0; // required for not smart-enough gcc
    term registered_name_atom = term_invalid_term();
    if (term_is_external_pid(target)) {
        node_atom_index = term_to_atom_index(term_get_external_node(target));
        node_creation = term_get_external_node_creation(target);
    } else {
        if (UNLIKELY(term_get_tuple_arity(target) != 2)) {
            RAISE_ERROR(BADARG_ATOM);
        }
        registered_name_atom = term_get_tuple_element(target, 0);
        term node_atom = term_get_tuple_element(target, 1);
        if (UNLIKELY(!term_is_atom(registered_name_atom) || !term_is_atom(node_atom))) {
            RAISE_ERROR(BADARG_ATOM);
        }
        if (node_atom == ctx->global->node_name) {
            // Unlike a bare name, {Name, node()} silently drops a send to a missing name.
            term recipient = globalcontext_get_registered_process(ctx->global, term_to_atom_index(registered_name_atom));
            if (recipient != UNDEFINED_ATOM) {
                globalcontext_send_message(ctx->global, term_to_local_process_id(recipient), payload);
            }
            return payload;
        }
        node_atom_index = term_to_atom_index(node_atom);
    }

    // Search for dhandle.
    struct ListHead *dist_connections = synclist_wrlock(&ctx->global->dist_connections);
    struct ListHead *item;
    LIST_FOR_EACH (item, dist_connections) {
        struct DistConnection *dist_connection = GET_LIST_ENTRY(item, struct DistConnection, head);
        if (dist_connection->node_atom_index == node_atom_index) {
            if (!term_is_invalid_term(registered_name_atom)) {
                dist_enqueue_reg_send_message(ctx->process_id, registered_name_atom, payload, dist_connection, ctx->global);
                synclist_unlock(&ctx->global->dist_connections);
                return payload;
            } else if (dist_connection_may_reach(dist_connection, node_creation)) {
                dist_enqueue_send_sender_message(ctx->process_id, target, payload, dist_connection, ctx->global);
                synclist_unlock(&ctx->global->dist_connections);
                return payload;
            } else {
                // creation doesn't match, but we don't need to connect
                // to a node with the proper creation
                synclist_unlock(&ctx->global->dist_connections);
                return payload;
            }
        }
    }

    struct DistConnection *new_conn_obj;
    term net_kernel_proc = dist_get_net_kernel_and_create_connection(&new_conn_obj, node_atom_index, dist_connections, ctx);
    if (UNLIKELY(term_is_atom(net_kernel_proc))) {
        synclist_unlock(&ctx->global->dist_connections);
        RAISE_ERROR(net_kernel_proc);
    }

    // Enqueue message
    if (!term_is_external_pid(target)) {
        dist_enqueue_reg_send_message(ctx->process_id, registered_name_atom, payload, new_conn_obj, ctx->global);
    } else {
        dist_enqueue_send_sender_message(ctx->process_id, target, payload, new_conn_obj, ctx->global);
    }

    // We can unlock list now
    synclist_unlock(&ctx->global->dist_connections);

    // Eventually, tell kernel to connect
    dist_net_kernel_send_connect(net_kernel_proc, new_conn_obj, node_atom_index, ctx);

    return payload;
}

void dist_spawn_reply(term req_id, term to_pid, bool link, bool monitor, term result, struct DistConnection *connection, GlobalContext *global)
{
    int flags = (link ? SPAWN_REPLY_FLAGS_LINK_CREATED : 0)
        | (monitor ? SPAWN_REPLY_FLAGS_MONITOR_CREATED : 0);
    // allocate tuple
    BEGIN_WITH_STACK_HEAP(TUPLE_SIZE(5), heap)
    term control_message = term_alloc_tuple(5, &heap);
    term_put_tuple_element(control_message, 0, term_from_int(OPERATION_SPAWN_REPLY));
    term_put_tuple_element(control_message, 1, req_id);
    term_put_tuple_element(control_message, 2, to_pid);
    term_put_tuple_element(control_message, 3, term_from_int(flags));
    term_put_tuple_element(control_message, 4, result);

    dist_enqueue_message(control_message, term_invalid_term(), connection, global);
    END_WITH_STACK_HEAP(heap, global)
}

void dist_send_payload_exit(struct LinkRemoteMonitor *monitor, term reason, Context *ctx)
{
    // Search for dhandle.
    struct ListHead *dist_connections = synclist_rdlock(&ctx->global->dist_connections);
    struct ListHead *item;
    LIST_FOR_EACH (item, dist_connections) {
        struct DistConnection *dist_connection = GET_LIST_ENTRY(item, struct DistConnection, head);
        if (dist_connection->id == monitor->connection_id) {
            dist_enqueue_exit_message(term_from_local_process_id(ctx->process_id), monitor, reason, dist_connection, ctx->global);
            break;
        }
    }

    synclist_unlock(&ctx->global->dist_connections);
    // If the connection was lost, link was broken.
}

term dist_send_link(term from_pid, term to_pid, uint64_t *connection_id, Context *ctx)
{
    int node_atom_index = term_to_atom_index(term_get_external_node(to_pid));
    uint32_t node_creation = term_get_external_node_creation(to_pid);

    // Search for dhandle.
    struct ListHead *dist_connections = synclist_wrlock(&ctx->global->dist_connections);
    struct ListHead *item;
    LIST_FOR_EACH (item, dist_connections) {
        struct DistConnection *dist_connection = GET_LIST_ENTRY(item, struct DistConnection, head);
        if (dist_connection->node_atom_index == node_atom_index) {
            if (dist_connection_may_reach(dist_connection, node_creation)) {
                dist_enqueue_link_message(from_pid, to_pid, dist_connection, ctx->global);
                *connection_id = dist_connection->id;
                synclist_unlock(&ctx->global->dist_connections);
                return TRUE_ATOM;
            } else {
                // Creation doesn't match, so pid no longer exists
                synclist_unlock(&ctx->global->dist_connections);
                RAISE_ERROR(NOPROC_ATOM);
            }
        }
    }

    struct DistConnection *new_conn_obj;
    term net_kernel_proc = dist_get_net_kernel_and_create_connection(&new_conn_obj, node_atom_index, dist_connections, ctx);
    if (UNLIKELY(term_is_atom(net_kernel_proc))) {
        synclist_unlock(&ctx->global->dist_connections);
        RAISE_ERROR(net_kernel_proc);
    }

    // Enqueue message
    dist_enqueue_link_message(from_pid, to_pid, new_conn_obj, ctx->global);
    *connection_id = new_conn_obj->id;

    // We can unlock list now
    synclist_unlock(&ctx->global->dist_connections);

    // Eventually, tell kernel to connect
    dist_net_kernel_send_connect(net_kernel_proc, new_conn_obj, node_atom_index, ctx);

    return TRUE_ATOM;
}

term dist_send_exit2(term to_pid, term reason, Context *ctx)
{
    if (dist_is_previous_instance_pid(to_pid, ctx->global)) {
        return TRUE_ATOM;
    }

    int node_atom_index = term_to_atom_index(term_get_external_node(to_pid));
    uint32_t node_creation = term_get_external_node_creation(to_pid);

    // Search for dhandle.
    struct ListHead *dist_connections = synclist_wrlock(&ctx->global->dist_connections);
    struct ListHead *item;
    LIST_FOR_EACH (item, dist_connections) {
        struct DistConnection *dist_connection = GET_LIST_ENTRY(item, struct DistConnection, head);
        if (dist_connection->node_atom_index == node_atom_index) {
            if (dist_connection_may_reach(dist_connection, node_creation)) {
                dist_enqueue_exit2_message(ctx->process_id, to_pid, reason, dist_connection, ctx->global);
            }
            // Creation doesn't match, so pid no longer exists
            synclist_unlock(&ctx->global->dist_connections);
            return TRUE_ATOM;
        }
    }

    struct DistConnection *new_conn_obj;
    term net_kernel_proc = dist_get_net_kernel_and_create_connection(&new_conn_obj, node_atom_index, dist_connections, ctx);
    if (UNLIKELY(term_is_atom(net_kernel_proc))) {
        synclist_unlock(&ctx->global->dist_connections);
        if (net_kernel_proc == NOPROC_ATOM) {
            // As in OTP, there is no error if this node is not alive
            return TRUE_ATOM;
        }
        RAISE_ERROR(net_kernel_proc);
    }

    // Enqueue message
    dist_enqueue_exit2_message(ctx->process_id, to_pid, reason, new_conn_obj, ctx->global);

    // We can unlock list now
    synclist_unlock(&ctx->global->dist_connections);

    // Eventually, tell kernel to connect
    dist_net_kernel_send_connect(net_kernel_proc, new_conn_obj, node_atom_index, ctx);

    return TRUE_ATOM;
}

void dist_send_unlink_id(uint64_t unlink_id, uint64_t connection_id, term from_pid, term to_pid, Context *ctx)
{
    // Search for dhandle. Do not use another connection to the same node: the other process may
    // already have set up a new link on it.
    struct ListHead *dist_connections = synclist_rdlock(&ctx->global->dist_connections);
    struct ListHead *item;
    LIST_FOR_EACH (item, dist_connections) {
        struct DistConnection *dist_connection = GET_LIST_ENTRY(item, struct DistConnection, head);
        if (dist_connection->id == connection_id) {
            dist_enqueue_unlink_id_or_ack_message(OPERATION_UNLINK_ID, unlink_id, from_pid, to_pid, dist_connection, ctx->global);
            break;
        }
    }

    synclist_unlock(&ctx->global->dist_connections);
}

void dist_send_unlink_id_ack(uint64_t unlink_id, term from_pid, term to_pid, Context *ctx)
{
    int node_atom_index = term_to_atom_index(term_get_external_node(to_pid));
    uint32_t node_creation = term_get_external_node_creation(to_pid);

    // Search for dhandle.
    struct ListHead *dist_connections = synclist_rdlock(&ctx->global->dist_connections);
    struct ListHead *item;
    LIST_FOR_EACH (item, dist_connections) {
        struct DistConnection *dist_connection = GET_LIST_ENTRY(item, struct DistConnection, head);
        if (dist_connection->node_atom_index == node_atom_index) {
            if (dist_connection->node_creation == node_creation) {
                dist_enqueue_unlink_id_or_ack_message(OPERATION_UNLINK_ID_ACK, unlink_id, from_pid, to_pid, dist_connection, ctx->global);
            }
            // Creation doesn't match, so pid no longer exists
            break;
        }
    }

    synclist_unlock(&ctx->global->dist_connections);
    // Silently do nothing if node is not connected
}

const struct Nif setnode_3_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_setnode_3
};

const struct Nif erts_internal_abort_pending_connection_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erts_internal_abort_pending_connection
};

const struct Nif dist_ctrl_get_data_notification_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_dist_ctrl_get_data_notification
};

const struct Nif dist_ctrl_get_data_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_dist_ctrl_get_data
};

const struct Nif dist_ctrl_put_data_nif = {
    .base.type = NIFFunctionType,
    .nif_ptr = nif_erlang_dist_ctrl_put_data
};
