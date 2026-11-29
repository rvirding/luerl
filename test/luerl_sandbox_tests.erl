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
%% Only the reply of the script process is taken from the mailbox, an
%% unrelated {error,_} message is left there.
unrelated_message_test() ->
    self() ! {error,unrelated},
    Reply = luerl_sandbox:run(<<"return 1">>, #{}, luerl_sandbox:init()),
    ?assertMatch({ok,[1],_}, Reply),
    ?assertEqual({messages,[{error,unrelated}]}, process_info(self(), messages)),
    receive {error,unrelated} -> ok end.
