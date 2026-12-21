-include("mcc.hrl").

-record(mcc_state, {os_env=[], app_env=[], override=[], config=[], overlay, overlay_every, overlay_last, tref, yaml_overlay, overlay_layers=[]}).
-record(mcc_event_state, {mod, state}).

%% A resolved overlay layer. `legacy' layers synthesize the historic
%% overlay_file / yaml_file keys; explicit layers come from the
%% `overlay_layers' config key. Merge order within the layers band is
%% legacy first, then explicit layers in declaration order.
-record(mcc_layer, {name, file, format = consult, writable = false, legacy = false, yaml_file}).

-define(MCC_OVERLAY_FILE, mcc_util:app_env(mcc, overlay_file, code:root_dir() ++ "/etc/overlay.config")).
-define(MCC_YAML_FILE, mcc_util:app_env(mcc, yaml_file, code:root_dir() ++ "/etc/overlay.yml")).
-define(MCC_OVERLAY_EVERY, mcc_util:app_env(mcc, overlay_every, undefined)).
-define(MCC_NAMESPACES, mcc_util:app_env(mcc, namespaces, undefined)).
-define(MCC_OVERLAY_LAYERS, mcc_util:app_env(mcc, overlay_layers, [])).

-define(info(F, A), logger:info("[mcc] " ++ F, A)).
-define(warning(F, A), logger:warning("[mcc] " ++ F, A)).
-define(error(F, A), logger:error("[mcc] " ++ F, A)).

-ifdef(build_vsn).
-vsn(?build_vsn).
-endif.
