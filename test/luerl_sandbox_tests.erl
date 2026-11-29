%% Copyright (C) 2025 Robert Virding, Dave Lucia
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%       http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.

-module(luerl_sandbox_tests).

-include_lib("eunit/include/eunit.hrl").

%% Running Lua code with luerl_sandbox:run/3 and its control flags.

%% Run S in the sandbox and return the reply and the time in msecs.
timed_run(S, Flags, St) ->
    T0 = erlang:monotonic_time(millisecond),
    Reply = luerl_sandbox:run(S, Flags, St),
    {Reply,erlang:monotonic_time(millisecond) - T0}.

%% max_time is kept when max_reductions is also set, even when the
%% script waits in an Erlang function and uses no reductions.
max_time_with_max_reductions_test() ->
    Slow = fun(_, St) -> receive after 2000 -> ok end, {[],St} end,
    {ok,St} = luerl:set_table_keys_dec([<<"slow">>], Slow, luerl_sandbox:init()),
    Flags = #{max_time => 200, max_reductions => 1000000000},
    {Reply,Time} = timed_run(<<"slow()">>, Flags, St),
    ?assertEqual({error,timeout}, Reply),
    ?assert(Time < 1000).
