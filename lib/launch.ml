open Common
open Handlers

let run env (config : _ Config.t) =
  let open Wayland in
  Eio.Switch.run
  @@ fun sw ->
  let transport = Unix_transport.connect ~sw ~net:env#net () in
  let display = Client.connect ~sw transport in
  let registry = Registry.of_display display in
  let window_set =
    try Manage.read_state config.layout with
    | _ -> Window_set.create config.layout config.workspaces
  in
  let layer_shell_proxy = Registry.bind registry (new River_layer_shell.v1) in
  let xkb_bindings_proxy = Registry.bind registry (new River_xkb_bindings.v2) in
  let rec window_manager_proxy =
    lazy (Registry.bind registry (window_manager_handler @@ Lazy.force wm))
  and wm =
    lazy
      (Wm.create
         window_set
         env
         window_manager_proxy
         xkb_bindings_proxy
         layer_shell_proxy
         config)
  in
  let (lazy wm) = wm in
  let (lazy _) = window_manager_proxy in
  let () = Wm.defer wm (fun () -> Manage.remove_dropped wm) in
  config.startup_hook wm
;;
