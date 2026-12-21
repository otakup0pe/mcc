-module(mcc_layer_test).

-include_lib("eunit/include/eunit.hrl").
-include("mcc_internal.hrl").

%%====================================================================
%% Pure resolution / merge helpers (no server)
%%====================================================================

%%--------------------------------------------------------------------
%% resolve_layers/3 -- legacy shim + explicit ordering
%%--------------------------------------------------------------------

resolve_legacy_only_test() ->
    Layers = mcc_store:resolve_layers("/tmp/o.config", "/tmp/o.yml", []),
    ?assertMatch([#mcc_layer{name = legacy, legacy = true, writable = false,
                             file = "/tmp/o.config", yaml_file = "/tmp/o.yml"}],
                 Layers).

resolve_legacy_absent_test() ->
    ?assertEqual([], mcc_store:resolve_layers(undefined, undefined, [])).

resolve_explicit_order_test() ->
    Specs = [#{name => a, file => "/tmp/a.conf", format => consult, writable => false},
             #{name => b, file => "/tmp/b.conf", format => consult, writable => true}],
    Layers = mcc_store:resolve_layers(undefined, undefined, Specs),
    ?assertMatch([#mcc_layer{name = a, writable = false},
                  #mcc_layer{name = b, writable = true}],
                 Layers).

resolve_legacy_then_explicit_test() ->
    %% Legacy synthesized layer sits FIRST, explicit layers follow in
    %% declaration order.
    Specs = [#{name => proposals, file => "/tmp/p.conf",
               format => consult, writable => true}],
    Layers = mcc_store:resolve_layers("/tmp/o.config", undefined, Specs),
    ?assertMatch([#mcc_layer{name = legacy, legacy = true},
                  #mcc_layer{name = proposals, writable = true}],
                 Layers).

resolve_rejects_writable_yaml_test() ->
    %% v1 restriction: writable => true requires format => consult. The
    %% offending spec is dropped, others survive.
    Specs = [#{name => bad, file => "/tmp/bad.yml",
               format => yaml, writable => true},
             #{name => good, file => "/tmp/good.conf",
               format => consult, writable => true}],
    Layers = mcc_store:resolve_layers(undefined, undefined, Specs),
    ?assertMatch([#mcc_layer{name = good, writable = true}], Layers),
    ?assertEqual(false, lists:keyfind(bad, #mcc_layer.name, Layers)).

resolve_readonly_yaml_ok_test() ->
    %% yaml is fine for a read-only layer.
    Specs = [#{name => y, file => "/tmp/y.yml",
               format => yaml, writable => false}],
    Layers = mcc_store:resolve_layers(undefined, undefined, Specs),
    ?assertMatch([#mcc_layer{name = y, format = yaml, writable = false}], Layers).

resolve_skips_malformed_test() ->
    Specs = [#{name => noname_missing},
             not_a_map,
             #{name => ok_layer, file => "/tmp/ok.conf",
               format => consult, writable => false}],
    Layers = mcc_store:resolve_layers(undefined, undefined, Specs),
    ?assertMatch([#mcc_layer{name = ok_layer}], Layers).

%%--------------------------------------------------------------------
%% layer_read/1 -- broken-world tolerance (no server)
%%--------------------------------------------------------------------

layer_read_missing_file_test() ->
    Layer = #mcc_layer{name = gone, file = "/tmp/definitely-not-here.conf",
                       format = consult, writable = true},
    ?assertEqual([], mcc_store:layer_read(Layer)).

layer_read_corrupt_file_test() ->
    File = tmp_file("corrupt"),
    ok = file:write_file(File, <<"this is not a valid erlang term at all !!!">>),
    Layer = #mcc_layer{name = c, file = File, format = consult, writable = true},
    ?assertEqual([], mcc_store:layer_read(Layer)),
    _ = file:delete(File).

%%--------------------------------------------------------------------
%% layer_write / layer_delete atomic round trips (no server)
%%--------------------------------------------------------------------

layer_write_roundtrip_test() ->
    File = tmp_file("write"),
    _ = file:delete(File),
    ok = mcc_store:layer_write(File, myns, host, "example.local"),
    ok = mcc_store:layer_write(File, myns, port, 8080),
    {ok, Terms} = file:consult(File),
    ?assertEqual("example.local", mcc_util:cfgget(myns, host, Terms, undefined)),
    ?assertEqual(8080, mcc_util:cfgget(myns, port, Terms, undefined)),
    _ = file:delete(File).

layer_delete_roundtrip_test() ->
    File = tmp_file("delete"),
    _ = file:delete(File),
    ok = mcc_store:layer_write(File, myns, host, "example.local"),
    ok = mcc_store:layer_write(File, myns, port, 8080),
    ok = mcc_store:layer_delete(File, myns, port),
    {ok, Terms} = file:consult(File),
    ?assertEqual("example.local", mcc_util:cfgget(myns, host, Terms, undefined)),
    ?assertEqual(undefined, mcc_util:cfgget(myns, port, Terms, undefined)),
    _ = file:delete(File).

%%====================================================================
%% Server-driven scenarios
%%====================================================================

server_test_() ->
    {foreach,
     fun setup/0,
     fun cleanup/1,
     [
      fun legacy_shim_equivalence/1,
      fun layer_merge_order/1,
      fun writable_set_persists_disk/1,
      fun writable_survives_restart/1,
      fun unset_shows_lower_layer/1,
      fun unknown_layer_rejected/1,
      fun non_writable_layer_rejected/1,
      fun unset_requires_layer/1,
      fun corrupt_layer_tolerated/1,
      fun set3_backward_compat/1
     ]}.

setup() ->
    Dir = tmp_dir(),
    ok = filelib:ensure_dir(filename:join(Dir, "x")),
    _ = application:load(mcc),
    reset_env(),
    Dir.

cleanup(Dir) ->
    stop_server(),
    reset_env(),
    application:unset_env(mcc, namespaces),
    _ = os:cmd("rm -rf " ++ Dir),
    ok.

%% Start (or restart) the mcc gen_server plus its event manager against
%% the currently-configured app env. Simulates a fresh boot reading from
%% disk.
start_server() ->
    stop_server(),
    {ok, _} = mcc_event:start_link(),
    {ok, Pid} = mcc:start_link(),
    Pid.

stop_server() ->
    stop_proc(mcc),
    stop_proc(mcc_event),
    ok.

stop_proc(Name) ->
    case whereis(Name) of
        undefined ->
            ok;
        Pid ->
            Ref = erlang:monitor(process, Pid),
            unlink(Pid),
            exit(Pid, shutdown),
            receive
                {'DOWN', Ref, process, Pid, _} -> ok
            after 2000 -> ok
            end
    end.

reset_env() ->
    application:unset_env(mcc, overlay_file),
    application:unset_env(mcc, yaml_file),
    application:unset_env(mcc, overlay_layers),
    application:unset_env(mcc, overlay_every),
    %% point legacy defaults at guaranteed-absent files so the always-on
    %% legacy shim contributes nothing unless a test opts in
    application:set_env(mcc, overlay_file, "/tmp/mcc-test-absent.config"),
    application:set_env(mcc, yaml_file, "/tmp/mcc-test-absent.yml"),
    application:set_env(mcc, namespaces, [myns, other]).

%%--------------------------------------------------------------------
%% Legacy shim equivalence: an overlay_file-only config behaves exactly
%% as the pre-layers code did -- the file's terms merge above app_env
%% and below os_env/override.
%%--------------------------------------------------------------------

legacy_shim_equivalence(Dir) ->
    fun() ->
        Overlay = filename:join(Dir, "legacy.config"),
        ok = write_config(Overlay, [{myns, [{host, "from.file"}, {port, 9000}]}]),
        application:set_env(mcc, overlay_file, Overlay),
        %% mcc sources app_env from the application NAMED by the namespace
        %% (application:get_all_env(myns)), so seed it there.
        application:set_env(myns, host, "from.appenv"),
        application:set_env(myns, timeout, 30),
        _ = start_server(),
        %% file wins over app_env
        ?assertEqual("from.file", mcc:get(myns, host, undefined)),
        ?assertEqual(9000, mcc:get(myns, port, undefined)),
        %% app_env-only key still shows
        ?assertEqual(30, mcc:get(myns, timeout, undefined)),
        application:unset_env(myns, host),
        application:unset_env(myns, timeout)
    end.

%%--------------------------------------------------------------------
%% Layer merge order: multiple explicit layers, declaration order wins.
%%--------------------------------------------------------------------

layer_merge_order(Dir) ->
    fun() ->
        Low = filename:join(Dir, "low.conf"),
        High = filename:join(Dir, "high.conf"),
        ok = write_config(Low, [{myns, [{a, low_a}, {b, low_b}]}]),
        ok = write_config(High, [{myns, [{b, high_b}]}]),
        application:set_env(mcc, overlay_layers,
                            [#{name => low, file => Low,
                               format => consult, writable => false},
                             #{name => high, file => High,
                               format => consult, writable => false}]),
        _ = start_server(),
        %% low-only key shows through
        ?assertEqual(low_a, mcc:get(myns, a, undefined)),
        %% later layer wins on conflict
        ?assertEqual(high_b, mcc:get(myns, b, undefined))
    end.

%%--------------------------------------------------------------------
%% Writable set -> value visible and written to disk in consult form.
%%--------------------------------------------------------------------

writable_set_persists_disk(Dir) ->
    fun() ->
        File = filename:join(Dir, "proposals.conf"),
        application:set_env(mcc, overlay_layers,
                            [#{name => proposals, file => File,
                               format => consult, writable => true}]),
        _ = start_server(),
        ok = mcc:set(myns, feature, enabled, #{layer => proposals}),
        ?assertEqual(enabled, mcc:get(myns, feature, undefined)),
        {ok, Terms} = file:consult(File),
        ?assertEqual(enabled, mcc_util:cfgget(myns, feature, Terms, undefined))
    end.

%%--------------------------------------------------------------------
%% Writable value survives a fresh rehash-from-disk (simulated restart).
%%--------------------------------------------------------------------

writable_survives_restart(Dir) ->
    fun() ->
        File = filename:join(Dir, "durable.conf"),
        application:set_env(mcc, overlay_layers,
                            [#{name => proposals, file => File,
                               format => consult, writable => true}]),
        _ = start_server(),
        ok = mcc:set(myns, durable_key, 42, #{layer => proposals}),
        %% restart against the same on-disk file
        _ = start_server(),
        ?assertEqual(42, mcc:get(myns, durable_key, undefined))
    end.

%%--------------------------------------------------------------------
%% unset removes the key from the writable layer; a lower layer shows
%% through afterwards.
%%--------------------------------------------------------------------

unset_shows_lower_layer(Dir) ->
    fun() ->
        Base = filename:join(Dir, "base.conf"),
        Writable = filename:join(Dir, "writable.conf"),
        ok = write_config(Base, [{myns, [{color, blue}]}]),
        application:set_env(mcc, overlay_layers,
                            [#{name => base, file => Base,
                               format => consult, writable => false},
                             #{name => proposals, file => Writable,
                               format => consult, writable => true}]),
        _ = start_server(),
        ok = mcc:set(myns, color, red, #{layer => proposals}),
        ?assertEqual(red, mcc:get(myns, color, undefined)),
        ok = mcc:unset(myns, color, #{layer => proposals}),
        %% lower (base) layer now shows through
        ?assertEqual(blue, mcc:get(myns, color, undefined))
    end.

%%--------------------------------------------------------------------
%% Rejections.
%%--------------------------------------------------------------------

unknown_layer_rejected(Dir) ->
    fun() ->
        File = filename:join(Dir, "p.conf"),
        application:set_env(mcc, overlay_layers,
                            [#{name => proposals, file => File,
                               format => consult, writable => true}]),
        _ = start_server(),
        ?assertEqual({error, unknown_layer},
                     mcc:set(myns, k, v, #{layer => nope})),
        ?assertEqual({error, unknown_layer},
                     mcc:unset(myns, k, #{layer => nope}))
    end.

non_writable_layer_rejected(Dir) ->
    fun() ->
        File = filename:join(Dir, "ro.conf"),
        ok = write_config(File, [{myns, [{k, v}]}]),
        application:set_env(mcc, overlay_layers,
                            [#{name => ro, file => File,
                               format => consult, writable => false}]),
        _ = start_server(),
        ?assertEqual({error, layer_not_writable},
                     mcc:set(myns, k, v2, #{layer => ro})),
        ?assertEqual({error, layer_not_writable},
                     mcc:unset(myns, k, #{layer => ro}))
    end.

unset_requires_layer(Dir) ->
    fun() ->
        File = filename:join(Dir, "p.conf"),
        application:set_env(mcc, overlay_layers,
                            [#{name => proposals, file => File,
                               format => consult, writable => true}]),
        _ = start_server(),
        ?assertEqual({error, layer_required}, mcc:unset(myns, k, #{}))
    end.

%%--------------------------------------------------------------------
%% Corrupt writable layer file tolerated: node comes up, layer empty,
%% and a subsequent write repairs it.
%%--------------------------------------------------------------------

corrupt_layer_tolerated(Dir) ->
    fun() ->
        File = filename:join(Dir, "corrupt.conf"),
        ok = file:write_file(File, <<"garbage not a term @@@">>),
        application:set_env(mcc, overlay_layers,
                            [#{name => proposals, file => File,
                               format => consult, writable => true}]),
        %% start must not crash
        _ = start_server(),
        ?assertEqual(undefined, mcc:get(myns, anything, undefined)),
        %% write repairs the file
        ok = mcc:set(myns, ok_key, ok_val, #{layer => proposals}),
        ?assertEqual(ok_val, mcc:get(myns, ok_key, undefined)),
        {ok, Terms} = file:consult(File),
        ?assertEqual(ok_val, mcc_util:cfgget(myns, ok_key, Terms, undefined))
    end.

%%--------------------------------------------------------------------
%% set/3 backward compat: in-memory override, evaporates at restart.
%%--------------------------------------------------------------------

set3_backward_compat(Dir) ->
    fun() ->
        File = filename:join(Dir, "unused.conf"),
        application:set_env(mcc, overlay_layers,
                            [#{name => proposals, file => File,
                               format => consult, writable => true}]),
        _ = start_server(),
        ok = mcc:set(myns, ephemeral, yes),
        ?assertEqual(yes, mcc:get(myns, ephemeral, undefined)),
        %% not written to any layer file
        ?assertEqual(false, filelib:is_file(File)),
        %% evaporates on restart
        _ = start_server(),
        ?assertEqual(undefined, mcc:get(myns, ephemeral, undefined))
    end.

%%====================================================================
%% helpers
%%====================================================================

write_config(File, Terms) ->
    Bin = iolist_to_binary([io_lib:format("~p.~n", [T]) || T <- Terms]),
    file:write_file(File, Bin).

tmp_dir() ->
    Base = case os:getenv("TMPDIR") of
               false -> "/tmp";
               "" -> "/tmp";
               D -> D
           end,
    Unique = integer_to_list(erlang:unique_integer([positive])),
    filename:join(Base, "mcc-layer-test-" ++ Unique).

tmp_file(Tag) ->
    Unique = integer_to_list(erlang:unique_integer([positive])),
    filename:join("/tmp", "mcc-layer-" ++ Tag ++ "-" ++ Unique ++ ".conf").
