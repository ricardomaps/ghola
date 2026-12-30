open Proto
open Handlers

let run env (config : _ Config.t) =
  let open Wayland in
  Eio.Switch.run
  @@ fun sw ->
  let transport = Unix_transport.connect ~sw ~net:env#net () in
  let display = Client.connect ~sw transport in
  let registry = Registry.of_display display in
  let layer_shell_proxy = Registry.bind registry (new River_layer_shell.v1) in
  let xkb_bindings_proxy = Registry.bind registry (new River_xkb_bindings.v2) in
  let wm = Wm.create env xkb_bindings_proxy layer_shell_proxy config in
  let window_manager_proxy = Registry.bind registry (window_manager_handler wm) in
  wm.window_manager_proxy <- Some window_manager_proxy;
  let workspace_manager = Registry.bind registry (new River_workspace_manager.v1) in
  wm.workspace_manager <- Some workspace_manager;
  config.startup_hook wm
;;
