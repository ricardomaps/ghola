open Common
open Handlers

let init_workspaces (wm : _ Wm.t) = 
  let manager = Option.get wm.workspace_manager in
  let capabilities = River_workspace.Capabilities.activate in
  let group = 
    let handler = Handlers.workspace_group_handler () in
    River_workspace_manager.create_workspace_group manager ~capabilities handler
  in
  let workspaces =
    Window_set.workspaces wm.window_set
    |> List.map (fun (workspace: _ Window_set.workspace) ->
      let handler = Handlers.workspace_handler wm workspace.tag in
      let proxy = River_workspace_group.create_workspace
            ~identifier:(Some workspace.tag)
            ~name:workspace.tag
            ~capabilities
            group
            handler
      in (workspace.tag, proxy)
    )
    |> StringMap.of_list
  in
  wm.workspace_group <- Some group;
  wm.workspaces <- workspaces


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
  let rec window_manager_proxy = lazy (Registry.bind registry (window_manager_handler wm))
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
  let _ = Lazy.force window_manager_proxy in
  let workspace_manager = Registry.bind registry (new River_workspace_manager.v1) in
  wm.workspace_manager <- Some workspace_manager;
  let () =
    Wm.defer wm (fun () ->
      Manage.remove_dropped wm;
      init_workspaces wm)
  in
  config.startup_hook wm
;;
