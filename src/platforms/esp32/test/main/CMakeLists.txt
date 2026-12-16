#
# This file is part of AtomVM.
#
# Copyright 2022 Davide Bettio <davide@uninstall.it>
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#    http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.
#
# SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
#

option(AVM_EPHYRA_TARGET_REPLAY "Replay the generated Ephyra target corpus instead of Unity tests" OFF)
set(EPHYRA_SRCS)
if(AVM_EPHYRA_TARGET_REPLAY)
    set(AVM_EPHYRA_SIM_DIR "${CMAKE_CURRENT_SOURCE_DIR}/../../../../../tools/ephyra/sim")
    set(AVM_EPHYRA_TARGET_CORPUS "${AVM_EPHYRA_SIM_DIR}/out/ephyra_corpus.c" CACHE FILEPATH "Generated Ephyra target corpus")
    if(NOT EXISTS "${AVM_EPHYRA_TARGET_CORPUS}")
        message(FATAL_ERROR "Ephyra target corpus not found at ${AVM_EPHYRA_TARGET_CORPUS}. Run `python3 tools/ephyra/sim/generate_corpus.py` from the repository root first.")
    endif()
    list(APPEND EPHYRA_SRCS
        "${AVM_EPHYRA_SIM_DIR}/ephyra_target_runner.c"
        "${AVM_EPHYRA_SIM_DIR}/ephyra_replay.c"
        "${AVM_EPHYRA_TARGET_CORPUS}"
    )
endif()

idf_component_register(SRCS "test_main.c" ${EPHYRA_SRCS}
                    INCLUDE_DIRS ".")

if(AVM_EPHYRA_TARGET_REPLAY)
    target_include_directories(${COMPONENT_LIB} PRIVATE "../../../../../tools/ephyra/csrc")
    set_source_files_properties("${AVM_EPHYRA_SIM_DIR}/ephyra_target_runner.c" PROPERTIES COMPILE_DEFINITIONS "AVM_SHIM_NO_ZLIB")
    target_compile_definitions(${COMPONENT_LIB} PRIVATE AVM_EPHYRA_TARGET_REPLAY)
endif()

add_subdirectory(test_erl_sources)
target_link_libraries(${COMPONENT_LIB} esp32_test_modules)
