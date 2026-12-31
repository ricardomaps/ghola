open Layout

let set_layout layout (wm : _ Wm.t) =
  wm.window_set
  <- WindowSet.map_current_workspace
       (fun current ->
          let (Layout ((module L), l)) = current.layout in
          ignore @@ L.handle_message wm l Message.ReleaseResources;
          { current with layout })
       wm.window_set
;;

let send_message message wm =
  Wm.windows
    (WindowSet.map_current_workspace (fun current ->
       let (Layout ((module L), layout)) = current.layout in
       match L.handle_message wm layout message with
       | None -> current
       | Some layout -> { current with layout = Layout ((module L), layout) }))
    wm
;;

let broadcast_message message wm =
  Wm.windows
    (WindowSet.map_workspaces (fun workspace ->
       let (Layout ((module L), layout)) = workspace.layout in
       match L.handle_message wm layout message with
       | None -> workspace
       | Some layout -> { workspace with layout = Layout ((module L), layout) }))
    wm
;;
