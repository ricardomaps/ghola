open Proto
open Handlers

let init_workspaces (wm : _ Wm.t) =
  let manager = Option.get wm.workspace_manager in
  let capabilities = River_workspace.Capabilities.activate in
  let group =
    let handler = Handlers.workspace_group_handler () in
    River_workspace_manager.create_workspace_group manager ~capabilities handler
  in
  wm.workspace_group <- Some group;
  WindowSet.workspaces wm.window_set
  |> List.iter (fun (workspace : _ WindowSet.workspace) ->
    let handler = Handlers.workspace_handler wm workspace.tag in
    let proxy =
      River_workspace_group.create_workspace
        ~identifier:(Some workspace.tag)
        ~name:workspace.tag
        ~capabilities
        group
        handler
    in
    Hashtbl.add wm.workspaces workspace.tag proxy)
;;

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
  let () = Wm.schedule_manage wm (fun () -> init_workspaces wm) in
  config.startup_hook wm
;;
