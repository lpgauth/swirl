-module(swirl_code_server_tests).
-include("test.hrl").

-compile(export_all).

-define(FLOW_MOD, swirl_flow_versioned).
-define(HOST, "127.0.0.1").

%% runners
swirl_code_server_test_() ->
    {setup,
        fun () -> setup() end,
        fun (State) -> cleanup(State) end,
        fun ({_Dir, _Peer, Node}) ->
            [{"stale module", {timeout, 30, fun () -> test_stale(Node) end}},
             {"missing module", {timeout, 30, fun () -> test_missing(Node) end}},
             {"swapped module", {timeout, 30, fun () -> test_swapped(Node) end}}]
        end}.

%% tests
test_missing(Node) ->
    erpc:call(Node, code, purge, [?FLOW_MOD]),
    erpc:call(Node, code, delete, [?FLOW_MOD]),
    ets_clear(Node),
    ?assertEqual({error, undef}, version(Node)),
    ?assertEqual([{{new}, {1}}], run_flow(Node)).

test_stale(Node) ->
    {ok, ?FLOW_MOD, Old} = compile_flow(old),
    {module, _} = erpc:call(Node, code, load_binary, [?FLOW_MOD, "old", Old]),
    ?assertNotEqual(swirl_code_server:version(?FLOW_MOD), version(Node)),
    ?assertEqual([{{new}, {1}}], run_flow(Node)),
    ?assertEqual(swirl_code_server:version(?FLOW_MOD), version(Node)).

test_swapped(Node) ->
    {ok, ?FLOW_MOD, Old} = compile_flow(old),
    ets_clear(Node),
    flush(),
    {ok, Flow} = start_flow(Node),
    ?assertEqual([{{new}, {1}}], emit_until_rows(Node, 150)),
    {module, _} = erpc:call(Node, code, load_binary, [?FLOW_MOD, "old", Old]),
    ets_clear(Node),
    Keys = lists:append([emit_keys(Node) || _ <- lists:seq(1, 100)]),
    swirl_flow:stop(Flow),
    ?assertEqual([{new}], lists:usort(Keys)),
    ?assertEqual(swirl_code_server:version(?FLOW_MOD), version(Node)).

%% utils
cleanup({Dir, Peer, _Node}) ->
    peer:stop(Peer),
    application:stop(swirl),
    code:del_path(Dir),
    code:purge(?FLOW_MOD),
    code:delete(?FLOW_MOD),
    file:del_dir_r(Dir),
    net_kernel:stop().

compile_flow(Tag) ->
    Lines = [
        "-module(swirl_flow_versioned).",
        "-export([map/3, reduce/3, output/4]).",
        "map(_, _, _) -> {{" ++ atom_to_list(Tag) ++ "}, {1}}.",
        "reduce(_, Row, _) -> Row.",
        "output(_, _, Rows, Pid) -> Pid ! {rows, Rows}."
    ],
    Forms = [begin
        {ok, Tokens, _} = erl_scan:string(Line),
        {ok, Form} = erl_parse:parse_form(Tokens),
        Form
    end || Line <- Lines],
    compile:forms(Forms).

emit_keys(Node) ->
    erpc:call(Node, swirl_stream, emit, [versioned, [{type, start}]]),
    receive
        {rows, Rows} -> [Key || {Key, _Counters} <- Rows]
    after 10 ->
        []
    end.

emit_until_rows(_Node, 0) ->
    timeout;
emit_until_rows(Node, N) ->
    erpc:call(Node, swirl_stream, emit, [versioned, [{type, start}]]),
    receive
        {rows, [{Key, _Counters} | _]} -> [{Key, {1}}]
    after 100 ->
        emit_until_rows(Node, N - 1)
    end.

ets_clear(Node) ->
    erpc:call(Node, ets, delete_all_objects, [swirl_code_server]).

flush() ->
    receive {rows, _} -> flush() after 0 -> ok end.

run_flow(Node) ->
    flush(),
    {ok, Flow} = start_flow(Node),
    Rows = emit_until_rows(Node, 150),
    swirl_flow:stop(Flow),
    Rows.

setup() ->
    os:cmd("epmd -daemon"),
    {ok, _} = net_kernel:start(['swirl_tests@127.0.0.1', longnames]),
    Dir = filename:join("_build", "versioned_flow"),
    {ok, ?FLOW_MOD, New} = compile_flow(new),
    ok = filelib:ensure_dir(filename:join(Dir, "x")),
    Beam = atom_to_list(?FLOW_MOD) ++ ".beam",
    ok = file:write_file(filename:join(Dir, Beam), New),
    {ok, Peer, Node} = peer:start(#{
        name => swirl_peer,
        host => ?HOST,
        longnames => true
    }),
    ok = erpc:call(Node, code, add_paths, [code:get_path()]),
    true = code:add_path(Dir),
    {module, ?FLOW_MOD} = code:load_file(?FLOW_MOD),
    swirl:start(),
    {ok, _} = erpc:call(Node, application, ensure_all_started, [swirl]),
    {Dir, Peer, Node}.

start_flow(Node) ->
    swirl_flow:start(?FLOW_MOD, [
        {heartbeat, 500},
        {mapper_window, 100},
        {reducer_window, 100},
        {output_opts, self()},
        {stream_names, [versioned]}
    ], [Node], node()).

version(Node) ->
    erpc:call(Node, swirl_code_server, version, [?FLOW_MOD]).
