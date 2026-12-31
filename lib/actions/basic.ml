open Proto
open Containers

let kill_focused_window (wm : _ Wm.t) =
  match WindowSet.focused_window wm.window_set with
  | None -> ()
  | Some window_id ->
    let window = Wm.get_window window_id wm in
    River_window.close window.proxy
;;

let restart (wm : _ Wm.t) =
  if Compile.recompile ~force:true wm.env#process_mgr ~fs:wm.env#fs
  then (
    try
      let wm_proxy = Option.get_exn_or "" wm.window_manager_proxy in
      River_window_manager.stop wm_proxy;
      Restart.save_state wm;
      wm.restart <- true
    with
    | _ -> prerr_endline "Could not write state file, aborting restart")
  else prerr_endline "Could not compile configuration, aborting restart"
;;

let toggle_floating (wm : _ Wm.t) =
  WindowSet.focused_window wm.window_set
  |> Option.iter (fun w ->
    if WindowSet.is_floating wm.window_set w
    then Wm.windows (WindowSet.tile w) wm
    else Wm.float_center wm w)
;;

let toggle_fullscreen (wm : _ Wm.t) =
  WindowSet.focused_window wm.window_set
  |> Option.iter (fun w ->
    Wm.windows
      (fun ws ->
         if WindowSet.is_fullscreen ws w
         then WindowSet.unfullscreen w ws
         else WindowSet.fullscreen w ws)
      wm)
;;
