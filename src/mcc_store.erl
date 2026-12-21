%% @author Jonathan Freedman
%% @copyright (c) 2012-2026 Jonathan Freedman
-module(mcc_store).
-author('jonafree@gmail.com').

-include("mcc_internal.hrl").
-include_lib("yamerl/include/yamerl_errors.hrl").

-export([render/1]).
-export([overlay_read/1, yaml_read/1]).
-export([resolve_layers/3, layer_read/1, layer_write/4, layer_delete/3]).
-ifdef(TEST).
-compile(export_all).
-endif.

%%--------------------------------------------------------------------
%% Layer resolution
%%
%% Turns the legacy overlay_file / yaml_file keys plus the explicit
%% overlay_layers config list into an ordered list of #mcc_layer{}
%% records. Order = merge order within the layers band (lowest priority
%% first): the synthesized legacy layer sits first, followed by the
%% explicit layers in declaration order. Explicit layers therefore win
%% over legacy files, and each explicit layer wins over the ones
%% declared before it. os_env and override still sit above the whole
%% band (applied by mcc:rehash/1).
%%
%% v1 restriction: a writable layer must use the consult format. A
%% writable => true, format => yaml spec is rejected here (logged and
%% dropped) so it can never reach the write path.
%%--------------------------------------------------------------------

resolve_layers(OverlayFile, YamlFile, Specs) ->
    Legacy = legacy_layer(OverlayFile, YamlFile),
    Explicit = resolve_specs(Specs, []),
    Legacy ++ Explicit.

legacy_layer(undefined, undefined) ->
    [];
legacy_layer(OverlayFile, YamlFile) ->
    [#mcc_layer{name = legacy, file = OverlayFile, yaml_file = YamlFile,
                format = consult, writable = false, legacy = true}].

resolve_specs([], Acc) ->
    lists:reverse(Acc);
resolve_specs([Spec | Tail], Acc) when is_map(Spec) ->
    case resolve_spec(Spec) of
        {ok, Layer} ->
            resolve_specs(Tail, [Layer | Acc]);
        {error, _} ->
            resolve_specs(Tail, Acc)
    end;
resolve_specs([Spec | Tail], Acc) ->
    ?error("ignoring malformed overlay layer spec ~p", [Spec]),
    resolve_specs(Tail, Acc).

resolve_spec(Spec) ->
    Name = maps:get(name, Spec, undefined),
    File = maps:get(file, Spec, undefined),
    Format = maps:get(format, Spec, consult),
    Writable = maps:get(writable, Spec, false),
    if
        not is_atom(Name); Name == undefined ->
            ?error("ignoring overlay layer with invalid name ~p", [Name]),
            {error, invalid_name};
        not is_list(File) ->
            ?error("ignoring overlay layer ~p with invalid file ~p", [Name, File]),
            {error, invalid_file};
        Format /= consult, Format /= yaml ->
            ?error("ignoring overlay layer ~p with invalid format ~p", [Name, Format]),
            {error, invalid_format};
        Writable, Format == yaml ->
            ?error("ignoring writable overlay layer ~p: yaml layers are not writable in v1", [Name]),
            {error, writable_requires_consult};
        not is_boolean(Writable) ->
            ?error("ignoring overlay layer ~p with invalid writable ~p", [Name, Writable]),
            {error, invalid_writable};
        true ->
            {ok, #mcc_layer{name = Name, file = File, format = Format,
                            writable = Writable, legacy = false}}
    end.

%%--------------------------------------------------------------------
%% Layer reading (broken-world tolerant)
%%
%% A missing or corrupt layer file NEVER breaks startup or rehash: the
%% offending layer is treated as empty and a warning is logged. The
%% legacy layer folds its consult file then its yaml file, matching the
%% historic overlay_file-then-yaml_file behavior exactly.
%%--------------------------------------------------------------------

layer_read(#mcc_layer{legacy = true, file = OverlayFile, yaml_file = YamlFile}) ->
    overlay_read(OverlayFile) ++ yaml_read(YamlFile);
layer_read(#mcc_layer{format = consult, file = File}) ->
    overlay_read(File);
layer_read(#mcc_layer{format = yaml, file = File}) ->
    yaml_read(File).

%%--------------------------------------------------------------------
%% Atomic writes to a consult layer file
%%
%% layer_write/4 and layer_delete/3 read the current file, apply the
%% delta against the on-disk terms, and rewrite the whole file
%% atomically (temp file in the same directory + rename). A corrupt
%% existing file is treated as empty (warned) rather than blocking the
%% write.
%%--------------------------------------------------------------------

layer_write(File, Namespace, Key, Value) ->
    Terms0 = overlay_read(File),
    Terms1 = mcc_util:cfgset(Namespace, Key, Value, Terms0),
    write_terms(File, Terms1).

layer_delete(File, Namespace, Key) ->
    Terms0 = overlay_read(File),
    Terms1 = mcc_util:cfgdel(Namespace, Key, Terms0),
    write_terms(File, Terms1).

write_terms(File, Terms) ->
    Bin = serialize_terms(Terms),
    Tmp = File ++ ".mcc-tmp",
    case file:write_file(Tmp, Bin) of
        ok ->
            case file:rename(Tmp, File) of
                ok ->
                    ok;
                {error, Reason} = Error ->
                    ?error("unable to rename ~s -> ~s : ~p", [Tmp, File, Reason]),
                    _ = file:delete(Tmp),
                    Error
            end;
        {error, Reason} = Error ->
            ?error("unable to write layer file ~s : ~p", [Tmp, Reason]),
            Error
    end.

serialize_terms(Terms) ->
    iolist_to_binary([io_lib:format("~p.~n", [Term]) || Term <- Terms]).

yaml_read(undefined) ->
    [];
yaml_read(File) when is_list(File) ->
    try yamerl_constr:file(File) of
        [L] when is_list(L) ->
            F = fun({K, V}) when is_list(K) ->
                         {list_to_atom(K), V}
                 end,
            UF = fun({K, V}) when is_list(K), is_list(V) ->
                         {list_to_atom(K), lists:map(F, V)}
                 end,
            lists:map(UF, L)
    catch
        throw:#yamerl_exception{errors=[#yamerl_parsing_error{name = file_open_failure}]} ->
            []
    end.

overlay_read(undefined) ->
    [];
overlay_read(File) ->
    case file:consult(File) of
        {ok, Overlay} ->
            Overlay;
        {error, enoent} ->
            [];
        {error, {Line, erl_parse, M}} ->
            ?warning("unable to read overlay ~s line ~p : ~s", [File, Line, lists:flatten(M)]),
            [];
        {error, Reason} ->
            ?warning("unable to read overlay ~s : ~p", [File, Reason]),
            []
    end.

render(Terms) ->
    compile(render(mcc_terms, Terms)).
render(Mod, Terms) ->
    render(Terms, lists:reverse(header(Mod, Terms)), 5).
render([], Forms, Line) ->
    lists:reverse([{eof, a(Line + 1)} | Forms]);
render([{Name, Terms}|Tail], Forms, Line) ->
    render(Tail, [{function, a(Line), Name, 1, render_namespace(Name, Terms, [], Line + 1)} | Forms], Line + 1).

render_namespace(_Name, [], Clauses, _Line) ->
    lists:reverse(Clauses);
render_namespace(Name, [{Key, Value} | Terms], Clauses, Line) ->
    render_namespace(Name, Terms, [{clause, a(Line), [{atom, a(Line), Key}], [], [{tuple, a(Line), [{atom, a(Line), ok}, render_value(Line, Value)]}]}|Clauses], Line + 1).

render_value(Line, Value) when is_atom(Value) ->
    {atom, a(Line), Value};
render_value(Line, Value) when is_integer(Value) ->
    {integer, a(Line), Value};
render_value(Line, Value) when is_float(Value) ->
    {float, a(Line), Value};
render_value(Line, []) ->
    {nil, a(Line)};
render_value(Line, Value) when is_list(Value) ->
    case io_lib:printable_unicode_list(Value) of
	true ->
	    {string, a(Line), Value};
	false ->
	    render_list(Line, lists:reverse(Value))
    end;
render_value(Line, Value) when is_tuple(Value) ->
    {tuple, a(Line), lists:map(fun(A) ->
				    render_value(Line, A)
			    end, tuple_to_list(Value))};
render_value(Line, Value) when is_binary(Value) ->
    {bin, a(Line), lists:map(fun(E) ->
				  {bin_element, a(Line), render_value(Line, E), default, default}
			  end, binary_to_list(Value))};
render_value(Line, Value) when is_map(Value) ->
    Pairs = maps:to_list(Value),
    {map, a(Line), lists:map(fun({K, V}) ->
        {map_field_assoc, a(Line), render_value(Line, K), render_value(Line, V)}
    end, Pairs)}.

render_list(Line, [H|T]) ->
    render_list(Line, T, {cons, a(Line), render_value(Line, H), {nil, a(Line)}}).
render_list(_Line, [], Result) ->
    Result;
render_list(Line, [H|T], Result) ->
    render_list(Line, T, {cons, a(Line), render_value(Line, H), Result}).

%% extract from mod
%% {_,_,Bin}=compile:file(Mod,[debug_info,export_all,binary]), {ok,{_,[{abstract_code,{_,R}}]}} = beam_lib:chunks(Bin, [abstract_code]),
%%                  io:format("~p~n",[R]).

header(Mod, Terms) ->
    Namespaces = lists:map(fun({Name, _}) -> {Name, 1} end, Terms),
    [
     {attribute, a(1), module, Mod},
     {attribute, a(3), export, Namespaces}
    ].

compile(Forms) ->
    case compile:forms(Forms) of
	{ok, Mod, Code} ->
	    code:purge(Mod),
	    code:delete(Mod),
	    {module, Mod} = code:load_binary(Mod, preloaded, Code),
	    ok
    end.

a(Line) -> erl_anno:new(Line).
