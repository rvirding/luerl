%%% @author Hans-Christian Esperer <hc@hcesperer.org>
%%% @copyright (C) 2015, Hans-Christian Esperer
%%% Licensed under the Apache License, Version 2.0 (the "License");
%%% you may not use this file except in compliance with the License.
%%% You may obtain a copy of the License at
%%%
%%%       http://www.apache.org/licenses/LICENSE-2.0
%%%
%%% Unless required by applicable law or agreed to in writing,
%%% software distributed under the License is distributed on an "AS
%%% IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either
%%% express or implied.  See the License for the specific language
%%% governing permissions and limitations under the License.
%%%
%%% @doc
%%
%%% @end
%%% Created : 11 Jan 2015 by Hans-Christian Esperer <hc@hcesperer.org>

-module(luerl_funcall_tests).

-include_lib("eunit/include/eunit.hrl").
-import(luerl_lib, [lua_error/2]).

-export([bad_return_value/3]).

external_fun_test() ->
    State = luerl:init(),
    F = fun(Args, S) ->
                %% Must decode the args and encode the return value.
                [A] = luerl:decode_list(Args, S),
                luerl:encode_list([A + 2, [A + 3, A + 4]], S)
        end,
    {ok, State1} = luerl:set_table_keys_dec([<<"testFun">>], F, State),
    Chunk = <<"function test(i)\n"
              "  local a, b = testFun(i)\n"
              "  return (a == i + 2), (b[1] == i + 3), (b[2] == i + 4)\n"
              "end\n">>,
    {ok, _, State2} = luerl:do(Chunk, State1),
    {ok, Res, _State3} = luerl:call_function_dec([test], [2], State2),
    [BoolVal, BoolVal2, BoolVal3] = Res = [true,true,true],
    ?assertEqual(true, BoolVal),
    ?assertEqual(true, BoolVal2),
    ?assertEqual(true, BoolVal3).

%% If an error happens in a function call inside Erlang,
%% allow the user to propagate it up
external_error_test() ->
    State = luerl:init(),
    F = fun([Func], S) ->
                case luerl:call(Func, [], S) of
                    {ok, Ret, S1} -> {Ret, S1};
                    Error -> Error
                end
        end,
    {ok, State1} = luerl:set_table_keys_dec([<<"foo">>], F, State),
    Chunk = <<"global = 1\n"
              "local success, message =\n"
              "  pcall(function()\n"
              "    return foo(function()\n"
              "    global = 2\n"
              "    error(\"whoopsie\")\n"
              "    return \"yay\"\n"
              "  end)\n"
              "end)\n"
              "return global, success, message\n">>,
    {ok, [Global, Success, Message], _State2} = luerl:do(Chunk, State1),
    ?assertEqual(Global, 2),
    ?assertEqual(Success, false),
    ?assertEqual(Message, <<"whoopsie">>).

pcall_error_test() ->
    State = luerl:init(),
    F = fun([Message], S) ->
                lua_error(Message, S)
        end,
    {ok, State1} = luerl:set_table_keys_dec([<<"foo">>], F, State),
    ?assertMatch({lua_error, <<"one">>, _State}, luerl:call_function_dec([foo], [<<"one">>], State1)),
    ?assertMatch({lua_error, <<"two">>, _State}, luerl:do(<<"return foo(\"two\")">>, State1)),
    ?assertMatch({ok, [false, <<"three!">>], _State}, luerl:do(<<"return pcall(function()\nreturn foo(\"three\")\nend)\n">>, State1)).

bad_return_value_test() ->
    State = luerl:init(),
    F = fun(_Args, S) ->
                {bad_value, S}
        end,
    {ok, State1} = luerl:set_table_keys_dec([<<"foo">>], F, State),
    ?assertMatch({lua_error, illegal_return_value, _State}, luerl:call_function_dec([foo], [], State1)),
    Chunk = <<"return foo();">>,
    ?assertMatch({lua_error, illegal_return_value, _State}, luerl:do_dec(Chunk, State1)).

propagate_error_mfa_pcall_test() ->
    State = luerl:init(),
    {ok, State1} = luerl:set_table_keys_dec([<<"foo">>], {luerl_funcall_tests, bad_return_value, []}, State),
    ?assertMatch({lua_error, something_bad_happened, _State}, luerl:call_function_dec([foo], [], State1)),
    Chunk = <<"global = 1\n"
              "local success, message =\n"
              "pcall(function()\n"
              "  global = 2\n"
              "  return foo();\n"
              "end)\n"
              "return global, success, message\n">>,
    ?assertMatch({ok, [2, false, <<"something_bad_happened!">>], _State}, luerl:do_dec(Chunk, State1)).

bad_return_value_pcall_test() ->
    State = luerl:init(),
    F = fun(_Args, S) ->
                {bad_value, S}
        end,
    {ok, State1} = luerl:set_table_keys_dec([<<"foo">>], F, State),
    ?assertMatch({lua_error, illegal_return_value, _State}, luerl:call_function_dec([foo], [], State1)),
    Chunk = <<"global = 1\n"
              "local success, message =\n"
              "pcall(function()\n"
              "  global = 2\n"
              "  return foo();\n"
              "end)\n"
              "return global, success, message\n">>,
    ?assertMatch({ok, [2, false, <<"illegal format of return value">>], _State}, luerl:do_dec(Chunk, State1)).

return_lib_function_test() ->
    State = luerl:init(),
    {ok, _, State1} =
        luerl:do(<<"function test()\n  return string.find  end\n">>, State),
    {ok, [{M,F,A}], _State2} = luerl:call_function_dec([test], [1], State1),
    {Res, _State3} = apply(M, F, [A, [<<"barfooblafasel">>, <<"foo">>], State1]),
    ?assertEqual([4, 6], Res).

define_fun_in_lua_test() ->
    State = luerl:init(),
    Chunk = <<"function mkadder(incby)\n"
              "  return function(i)\n"
              "    print(\"Call into Luerl!\")\n"
              "    return i + incby\n"
              "  end\n"
              "end\n">>,
    {ok, _, State1} = luerl:do(Chunk, State),
    {ok, [Fun2], State2} = luerl:call_function_dec([mkadder], [1], State1),
    {ok, [Fun3], State3} = luerl:call_function_dec([mkadder], [2], State1),

    %% Should really decode the return value, but it is only a number.
    ?assertMatch({[5], _}, Fun2([4], State2)),
    ?assertMatch({[5.0],_}, Fun2([4.0], State2)),
    ?assertMatch({[6], _}, Fun3([4], State3)).

define_fun2_in_lua_test() ->
    State = luerl:init(),
    Chunk = <<"function mklist(numentries)\n"
              "  return function(entryval)\n"
              "    local list = {}\n"
              "    for i = 1,numentries do\n"
              "      list[i] = entryval\n"
              "    end\n"
              "    return list\n"
              "  end\n"
              "end\n">>,
    {ok, _, State1} = luerl:do(Chunk, State),

    %% Build a luerl function and safely call it.
    {Emklist, St2} = luerl:encode_list([mklist], State1),
    {ok, [Efunc5], St3} = luerl:call_function(Emklist, [5], St2),
    {ok, Res20, St4} = luerl:call_function(Efunc5, [4], St3),
    ?assertMatch([[{1,4}, {2,4}, {3,4}, {4,4}, {5,4}]],
                 luerl:decode_list(Res20, St4)),

    %% Build an Erlang fun and just unsafely call it.
    {ok, [Fun2], State2} = luerl:call_function_dec([mklist], [5], State1),
    {Res21,State21} = Fun2([4], State2),
    ?assertMatch([[{1,4}, {2,4}, {3,4}, {4,4}, {5,4}]],
                 luerl:decode_list(Res21, State21)),
    {Res22,State22} = Fun2([4.0], State2),
    ?assertMatch([[{1,4.0}, {2,4.0}, {3,4.0}, {4,4.0}, {5,4.0}]],
                 luerl:decode_list(Res22, State22)),

    {ok, [Fun3], State3} = luerl:call_function_dec([mklist], [10], State1),
    {Res3, State31} = Fun3([4], State3),
    ?assertMatch([[{1,4}, {2,4}, {3,4}, {4,4}, {5,4},
                   {6,4}, {7,4}, {8,4}, {9,4}, {10,4}]],
                 luerl:decode_list(Res3, State31)).

newindex_metamethod_test() ->
    State = luerl:init(),
    Chunk = <<"local t = {}\n"
              "local m = setmetatable({}, {__newindex = function (tab, key, value)\n"
              "t[key] = value\n"
              "end})\n\n"
              "m[123] = 456\n"
              "return t[123], m[123]">>,
    {ok, [TVal, MVal], _State1} = luerl:do_dec(Chunk, State),
    ?assertEqual(456, TVal),
    ?assertEqual(nil, MVal).

local_function_recursion_test() ->
    State = luerl:init(),
    Chunk = <<"local function fact(n)\n"
              "  if n <= 1 then return 1 else return n * fact(n - 1) end\n"
              "end\n"
              "return fact(5)">>,
    {ok, [Res], _State1} = luerl:do_dec(Chunk, State),
    ?assertEqual(120, Res).

local_assign_function_recursion_test() ->
    State = luerl:init(),
    Chunk = <<"local fact\n"
              "fact = function(n)\n"
              "  if n <= 1 then return 1 else return n * fact(n - 1) end\n"
              "end\n"
              "return fact(5)">>,
    {ok, [Res], _State1} = luerl:do_dec(Chunk, State),
    ?assertEqual(120, Res).

local_function_stacktrace_name_test() ->
    %% A named local function keeps its name in the stack trace, like the
    %% other named forms; only genuinely anonymous functions are unnamed.
    State0 = luerl:init(),
    Chunk = <<"local function foo() error('boom') end\nfoo()">>,
    {lua_error, _E, State1} = luerl:do_dec(Chunk, State0),
    Names = [N || {N, _, _} <- luerl:get_stacktrace(State1)],
    ?assert(lists:member(<<"foo">>, Names)).

anonymous_function_stacktrace_name_test() ->
    State0 = luerl:init(),
    Chunk = <<"local foo = function() error('boom') end\nfoo()">>,
    {lua_error, _E, State1} = luerl:do_dec(Chunk, State0),
    Names = [N || {N, _, _} <- luerl:get_stacktrace(State1)],
    ?assertNot(lists:member(<<"foo">>, Names)).

%% The line of a stack trace entry is the line being executed in that
%% function, also when the call is inside a loop. A loop pushes a loop frame
%% on top of the line of the loop statement, so the stale line of the loop
%% statement must not replace the line inside the loop body.

stacktrace_lines(Chunk) ->
    State0 = luerl:init(),
    {lua_error, _E, State1} = luerl:do_dec(Chunk, State0),
    [Line || {_Name, _Args, Info} <- luerl:get_stacktrace(State1),
             {line, Line} <- Info].

stacktrace_line_in_numeric_for_test() ->
    %% The script from the bug report: the failing call is on line 4.
    Chunk = <<"print(\"line1\")\n"
              "for i=1,10 do\n"
              "    print(\"line3\")\n"
              "    noSuchFunction()\n"
              "end\n">>,
    ?assertEqual(4, lists:last(stacktrace_lines(Chunk))).

stacktrace_line_in_generic_for_test() ->
    Chunk = <<"local t = {1, 2}\n"
              "for _, v in ipairs(t) do\n"
              "    error('boom')\n"
              "end\n">>,
    ?assertEqual([3], stacktrace_lines(Chunk)).

stacktrace_line_in_while_and_repeat_test() ->
    While = <<"local i = 0\n"
              "while i < 3 do\n"
              "    i = i + 1\n"
              "    error('boom')\n"
              "end\n">>,
    ?assertEqual([4], stacktrace_lines(While)),
    Repeat = <<"local i = 0\n"
               "repeat\n"
               "    i = i + 1\n"
               "    error('boom')\n"
               "until i > 2\n">>,
    ?assertEqual([4], stacktrace_lines(Repeat)).

stacktrace_line_in_nested_loops_test() ->
    Chunk = <<"for i = 1, 2 do\n"
              "    for j = 1, 2 do\n"
              "        while true do\n"
              "            error('boom')\n"
              "        end\n"
              "    end\n"
              "end\n">>,
    ?assertEqual([4], stacktrace_lines(Chunk)).

stacktrace_line_in_loop_in_called_function_test() ->
    %% Every function in the trace has its own line: the loop in f, and
    %% the call of f in the loop at the top level.
    Chunk = <<"function f()\n"
              "    for i = 1, 3 do\n"
              "        error('boom')\n"
              "    end\n"
              "end\n"
              "\n"
              "for i = 1, 3 do\n"
              "    f()\n"
              "end\n">>,
    ?assertEqual([3, 8], stacktrace_lines(Chunk)).

stacktrace_line_after_loop_test() ->
    %% After a loop, also one left with break, the line is still that of
    %% the failing statement.
    Loop = <<"for i = 1, 2 do\n"
             "    local x = i\n"
             "end\n"
             "error('boom')\n">>,
    ?assertEqual([4], stacktrace_lines(Loop)),
    Break = <<"for i = 1, 3 do\n"
              "    if i == 2 then\n"
              "        break\n"
              "    end\n"
              "end\n"
              "error('boom')\n">>,
    ?assertEqual([6], stacktrace_lines(Break)).

bad_return_value(_Arg, _Args, State) ->
    lua_error(something_bad_happened, State).
