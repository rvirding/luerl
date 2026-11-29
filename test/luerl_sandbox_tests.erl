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

%% A script process which exits is reported at once with its exit
%% reason, not as a timeout when max_time is up.
exit_reason_test() ->
    Crash = fun(_, _) -> exit(boom) end,
    {ok,St} = luerl:set_table_keys_dec([<<"crash">>], Crash, luerl_sandbox:init()),
    {Reply,Time} = timed_run(<<"crash()">>, #{max_time => 2000}, St),
    ?assertEqual({error,boom}, Reply),
    ?assert(Time < 1000).

%% A script process killed by a heap limit in spawn_opts is also
%% reported at once.
heap_limit_test() ->
    Flags = #{max_time => 2000,
              spawn_opts => [{max_heap_size,#{size => 100000}}]},
    S = <<"local t = {} for i = 1, 10000000 do t[i] = i end">>,
    {Reply,Time} = timed_run(S, Flags, luerl_sandbox:init()),
    ?assertEqual({error,killed}, Reply),
    ?assert(Time < 1000).

%% No message from the script process is left in the mailbox.
empty_mailbox_test() ->
    {ok,[1],_} = luerl_sandbox:run(<<"return 1">>, #{}, luerl_sandbox:init()),
    ?assertEqual({messages,[]}, process_info(self(), messages)).
