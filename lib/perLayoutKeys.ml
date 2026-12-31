open ContainersLabels

let choose_action_by_layout f (wm : _ Wm.t) =
  let workspace = WindowSet.current_workspace wm.window_set in
  let (Layout.Layout ((module L), l)) = workspace.layout in
  let desc = L.description l in
  f desc wm
;;

let bind_by_layout binds =
  let chooser layout =
    match List.assoc_opt ~eq:String.equal layout binds with
    | Some action -> action
    | None ->
      (match List.assoc_opt ~eq:String.equal "" binds with
       | Some action -> action
       | None -> fun _ -> ())
  in
  choose_action_by_layout chooser
;;
