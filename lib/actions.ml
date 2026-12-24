open Proto
open Containers
open Layout
open Wm
include Commands

let spawn cmd wm =
  Eio.Process.run
    wm.env#process_mgr
    [ "sh"; "-c"; {|setsid -f sh -c "$1" </dev/null >/dev/null 2>&1|}; "spawn"; cmd ]
;;

let kill_focused_window wm =
  match WindowSet.focused_window wm.window_set with
  | None -> ()
  | Some window_id ->
    let window = get_window window_id wm in
    River_window.close window.proxy
;;

let set_layout layout wm =
  wm.window_set
  <- WindowSet.map_current_workspace
       (fun current ->
          let (Layout ((module L), l)) = current.layout in
          ignore @@ L.handle_message wm l Message.ReleaseResources;
          { current with layout })
       wm.window_set
;;

let restart wm =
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

let resize_window ?(edges = Edges.(union bottom right)) window_id wm =
  let window = get_window window_id wm in
  let operation =
    Operation.Resize
      { edges; window = window_id; dx = 0l; dy = 0l; start_rect = window.dimensions }
  in
  let seat = get_seat wm in
  seat.operation <- Some operation;
  River_seat.op_start_pointer seat.proxy;
  River_window.inform_resize_start window.proxy
;;

let move_window window_id wm =
  let seat = get_seat wm in
  let window = get_window window_id wm in
  let operation =
    Operation.Move
      { window = window_id
      ; start_x = window.dimensions.x
      ; start_y = window.dimensions.y
      ; dx = 0l
      ; dy = 0l
      }
  in
  seat.operation <- Some operation;
  River_seat.op_start_pointer seat.proxy
;;

let toggle_floating wm =
  WindowSet.focused_window wm.window_set
  |> Option.iter (fun w ->
    if WindowSet.is_floating wm.window_set w
    then windows (WindowSet.tile w) wm
    else Wm.float_center wm w)
;;

let toggle_fullscreen wm =
  WindowSet.focused_window wm.window_set
  |> Option.iter (fun w ->
    windows
      (fun ws ->
         if WindowSet.is_fullscreen ws w
         then WindowSet.unfullscreen w ws
         else WindowSet.fullscreen w ws)
      wm)
;;
