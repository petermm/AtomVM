%% SPDX-License-Identifier: Apache-2.0 OR LGPL-2.1-or-later
-module(stm32_sd).
-export([init/0, read_block/1, write_block/2]).

-spec init() -> ok | error.
init() -> erlang:nif_error(undefined).

-spec read_block(non_neg_integer()) -> {ok, <<_:4096>>} | error.
read_block(_LBA) -> erlang:nif_error(undefined).

-spec write_block(non_neg_integer(), <<_:4096>>) -> ok | error.
write_block(_LBA, _Block) -> erlang:nif_error(undefined).
