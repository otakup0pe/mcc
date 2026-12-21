%% @author Jonathan Freedman
%% @copyright (c) 2012-2026 Jonathan Freedman
%%
%% Merge order (lowest priority to highest):
%%
%%   app_env < [overlay layers band] < os_env < override
%%
%% The overlay layers band is an ordered list of layers resolved at init
%% (and re-resolved on rehash). Within the band, layers are merged in the
%% order they appear -- later layers win over earlier ones. The band is
%% built as:
%%
%%   1. A synthesized read-only "legacy" layer, present whenever the
%%      historic `overlay_file' and/or `yaml_file' config keys are set.
%%      It folds the consult overlay_file then the yaml_file, preserving
%%      the exact pre-layers behavior and priority position (between
%%      app_env and os_env). This is a SHIM: configs using only the
%%      legacy keys behave byte-identically to before layers existed.
%%
%%   2. The explicit `overlay_layers' config list, in declaration order.
%%      Each spec is a map #{name, file, format, writable}. Explicit
%%      layers sit ABOVE the legacy layer, so an explicit layer wins over
%%      a legacy file when both define the same key -- the natural upgrade
%%      path (add an explicit writable layer over an existing ansible
%%      overlay_file without changing precedence of the base file).
%%
%% `override' (mcc:set/3, in-memory, non-persistent) stays at the top and
%% os_env stays above the whole band, exactly as before.
%%
%% Writable layers (writable => true, consult only) are rewritten
%% atomically through the gen_server via mcc:set/4 and mcc:unset/3; all
%% writes serialize through handle_call.
-module(mcc).
-author('jonafree@gmail.com').
-behaviour(gen_server).

-export([start_link/0, start/0, rehash/0, flush/0]).
-export([init/1, handle_cast/2, handle_call/3, handle_info/2, terminate/2, code_change/3]).
-export([set/3, set/4, unset/3, get/3, list/0, list/1, all/0, info/0]).
-ifdef(TEST).
-compile(export_all).
-endif.

-include("mcc_internal.hrl").

start() ->
    lists:foreach(fun(A) ->
                          application:start(A)
                  end, [sasl, yamerl, mcc]).

info() ->
    {ok, R} = gen_server:call(?MODULE, info),
    R.

rehash() ->
    gen_server:cast(?MODULE, rehash).

list() ->
    gen_server:call(?MODULE, list).

list(N) ->
    gen_server:call(?MODULE, {list, N}).

flush() ->
    gen_server:cast(?MODULE, flush).

all() ->
    all(list(), []).
all([], R) ->
    R;
all([N|T], R) ->
    all(T, [{N, lists:map(fun(K) ->
                                  {K, get(N, K, undefined)}
                          end, list(N))}|R]).

start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

init([]) ->
    Overlay = p_overlay_file("MCC_OVERLAY_FILE", ?MCC_OVERLAY_FILE),
    Yaml = p_overlay_file("MCC_YAML", ?MCC_YAML_FILE),
    S0 = #mcc_state{
            overlay = Overlay,
            yaml_overlay = Yaml,
            overlay_layers = mcc_store:resolve_layers(Overlay, Yaml, ?MCC_OVERLAY_LAYERS),
            overlay_every = ?MCC_OVERLAY_EVERY
           },
    {ok, timer(rehash(S0))}.

p_overlay_file(Env, File) ->
    case os:getenv(Env) of
        false ->
            File;
        F when is_list(F) ->
            F
    end.

rehash_appenv(State) ->
    State#mcc_state{app_env = case ?MCC_NAMESPACES of
                                  N when is_list(N) ->
                                      rehash_appenv(N, []);
                                  undefined ->
                                      []
                              end}.

rehash_appenv([], Config) ->
    Config;
rehash_appenv([N|T], Config) ->
    case application:get_all_env(N) of
        [] ->
            rehash_appenv(T, Config);
        PL when is_list(PL) ->
            case lists:keydelete(included_applications, 1, PL) of
                [] ->
                    rehash_appenv(T, Config);
                PL0 when is_list(PL0) ->
                    rehash_appenv(T, [{N, PL0}|Config])
            end
    end.

rehash_osenv(State) ->
    State#mcc_state{os_env = case ?MCC_NAMESPACES of
                                 N when is_list(N) ->
                                     rehash_osenv(N, os:getenv(), []);
                                 undefined ->
                                     []
                             end}.
rehash_osenv([], _Env, Config) ->
    Config;
rehash_osenv([N|T], Env, Config) ->
    rehash_osenv(T, Env, lists:foldl(rehash_osenv_fun(N), Config, Env)).

rehash_osenv_fun(Namespace) ->
    fun
        (Env, Config) ->
	    case string:tokens(Env, "=") of
		[Entry, Value] ->
		    case string:find(Entry, string:to_upper(atom_to_list(Namespace))) of
			Entry ->
			    mcc_util:cfgset(Namespace, list_to_atom(string:prefix(string:to_lower(Entry), atom_to_list(Namespace) ++ "_")), mcc_util:autoval(Value), Config);
			_ ->
			    Config
		    end;
		_ ->
		    Config
	    end
    end.

timer(#mcc_state{tref = undefined, overlay_every = FE} = State) when is_integer(FE) ->
    case timer:send_after(FE * 1000, self(), tick) of
        {ok, TRef} ->
            State#mcc_state{tref = TRef}
    end;
timer(#mcc_state{tref = undefined, overlay_every = undefined} = State) ->
    State;
timer(#mcc_state{tref = TRef} = State) ->
    case timer:cancel(TRef) of
        {ok, cancel} ->
            timer(State#mcc_state{tref = undefined})
    end.

handle_info(rehash, State) ->
    {noreply, rehash(State)}.

handle_call({set, Name, Key, Value}, _From, State) ->
    {reply, ok, p_set(Name, Key, Value, State)};
handle_call({set, Name, Key, Value, Opts}, _From, State) ->
    {Reply, NewState} = p_set_layer(Name, Key, Value, Opts, State),
    {reply, Reply, NewState};
handle_call({unset, Name, Key, Opts}, _From, State) ->
    {Reply, NewState} = p_unset_layer(Name, Key, Opts, State),
    {reply, Reply, NewState};
handle_call(list, _From, State) ->
    {reply, p_list(State), State};
handle_call({list, Name}, _From, State) ->
    {reply, p_list(Name, State), State};
handle_call(info, _From, State) ->
    {reply, p_info(State), State}.

handle_cast(rehash, State) ->
    {noreply, p_tick(State)}.

terminate(_, _State) ->
    ok.

code_change(_, State, _) ->
    {ok, State}.

p_info(State) ->
    Layers = [ [{name, L#mcc_layer.name},
                {file, L#mcc_layer.file},
                {format, L#mcc_layer.format},
                {writable, L#mcc_layer.writable},
                {legacy, L#mcc_layer.legacy}]
               || L <- State#mcc_state.overlay_layers ],
    {ok, [
          {overlay, State#mcc_state.overlay},
          {yaml, State#mcc_state.yaml_overlay},
          {layers, Layers}
         ]}.

p_tick(State) ->
    timer(rehash(State)).

rehash(#mcc_state{overlay = F,
                  yaml_overlay = YF,
                  override = OVC
} = State) ->
    %% Re-resolve the explicit layers each rehash so config changes and
    %% newly-declared layers are picked up on the overlay_every poll. The
    %% legacy files remain the synthesized first layer.
    Layers = mcc_store:resolve_layers(F, YF, ?MCC_OVERLAY_LAYERS),
    S0 = rehash_appenv(State#mcc_state{overlay_layers = Layers}),
    S1 = rehash_osenv(S0),
    #mcc_state{app_env = AC,
	       os_env = OS} = S1,
    MF = fun(Layer, Config) ->
                 C1 =lists:foldl(fun merge_fun/2, Config, Layer),
                 C1
         end,
    LayerConfigs = [mcc_store:layer_read(L) || L <- Layers],
    %% Compose from the bands ONLY. The seed used to be the previous
    %% `config', i.e. this function's own last output -- and since the
    %% merge path only ever cfgsets, nothing could ever leave the
    %% composed config. That made the whole thing monotonic:
    %% set(Ns, Key, undefined) cfgdels from `override' and still
    %% answers ok, but the stale value survived in the seed forever, so
    %% a key set once could never be unset. app_env and os_env are both
    %% recomputed from live sources with a [] seed above, and the layer
    %% band is re-read from disk, so `config' holds nothing that is not
    %% derivable here.
    C0 = lists:foldl(MF, [], [AC] ++ LayerConfigs ++ [OS, OVC]),
    ok = mcc_store:render(C0),
    lists:foreach(notify_fun(S1#mcc_state.config), C0),
    S1#mcc_state{config = C0, overlay_layers = Layers}.


merge_namespace_fun(Name) ->
    fun
        ({K, V}, Config) ->
	    mcc_util:cfgset(Name, K, V, Config)
    end.
merge_fun({N, PL}, Config) ->
    lists:foldl(merge_namespace_fun(N), Config, PL).

notify_namespace_fun(Name, OldConfig) ->
    fun
        ({K, V}) ->
	    case mcc_util:cfgget(Name, K, OldConfig, undefined) of
		V ->
		    ok;
		Other ->
		    mcc_event:notify(#mcc{name = Name, key = K, value = V, old_value = Other})
	    end
    end.

notify_fun(OldConfig) ->
    fun
        ({Name, PL}) ->
	    lists:foreach(notify_namespace_fun(Name, OldConfig), PL)
    end.

get(Name, Key, Default) when is_atom(Name), is_atom(Key) ->
    try mcc_terms:Name(Key) of
        {ok, Value} ->
            Value
    catch
        error:function_clause -> Default;
        error:undef -> Default
    end.

set(Name, Key, Value) when is_atom(Name), is_atom(Key) ->
    ok = gen_server:call(?MODULE, {set, Name, Key, Value}).

%% set/4: when Opts carries a `layer' the value is written to that
%% writable layer's file (atomically) and persists across restart. With
%% no `layer' key it is identical to set/3 (in-memory override).
set(Name, Key, Value, Opts) when is_atom(Name), is_atom(Key), is_map(Opts) ->
    case maps:get(layer, Opts, undefined) of
        undefined ->
            set(Name, Key, Value);
        _Layer ->
            gen_server:call(?MODULE, {set, Name, Key, Value, Opts})
    end.

%% unset/3: v1 requires a `layer' opt; removes the key from that writable
%% layer's file and merged state. There is deliberately no override-layer
%% delete.
unset(Name, Key, Opts) when is_atom(Name), is_atom(Key), is_map(Opts) ->
    case maps:get(layer, Opts, undefined) of
        undefined ->
            {error, layer_required};
        _Layer ->
            gen_server:call(?MODULE, {unset, Name, Key, Opts})
    end.

p_set(Name, Key, Value, #mcc_state{override = Override} = State) ->
    OC = if Value == undefined ->
                 mcc_util:cfgdel(Name, Key, Override);
            true ->
                 mcc_util:cfgset(Name, Key, Value, Override)
         end,
    rehash(State#mcc_state{override = OC}).

p_set_layer(Name, Key, Value, Opts, State) ->
    LayerName = maps:get(layer, Opts, undefined),
    case find_writable_layer(LayerName, State) of
        {ok, #mcc_layer{file = File}} ->
            case mcc_store:layer_write(File, Name, Key, Value) of
                ok ->
                    {ok, rehash(State)};
                {error, _} = Error ->
                    {Error, State}
            end;
        {error, _} = Error ->
            {Error, State}
    end.

p_unset_layer(Name, Key, Opts, State) ->
    LayerName = maps:get(layer, Opts, undefined),
    case find_writable_layer(LayerName, State) of
        {ok, #mcc_layer{file = File}} ->
            case mcc_store:layer_delete(File, Name, Key) of
                ok ->
                    {ok, rehash(State)};
                {error, _} = Error ->
                    {Error, State}
            end;
        {error, _} = Error ->
            {Error, State}
    end.

find_writable_layer(LayerName, #mcc_state{overlay_layers = Layers}) ->
    case lists:keyfind(LayerName, #mcc_layer.name, Layers) of
        false ->
            {error, unknown_layer};
        #mcc_layer{writable = false} ->
            {error, layer_not_writable};
        #mcc_layer{writable = true} = Layer ->
            {ok, Layer}
    end.

p_list(#mcc_state{config = C}) ->
    F = fun
            ({N, _PL}) ->
                N
        end,
    lists:map(F, C).

p_list(Name, #mcc_state{config = C}) ->
    F = fun
            ({K, _V}) ->
                K
        end,
    case lists:keysearch(Name, 1, C) of
        false ->
            {error, badarg};
        {value, {Name, PL}} ->
            lists:map(F, PL)
    end.
