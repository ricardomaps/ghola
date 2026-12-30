open! Proto
open! ContainersLabels
open Int32

type 'layout t =
  { config : ('layout t, 'layout) Config.t
  ; xkb_bindings_proxy : [ `V2 ] River_xkb_bindings.t
  ; layer_shell_proxy : [ `V1 ] River_layer_shell.t
  ; queue : (unit -> unit) Queue.t
  ; env : Eio_unix.Stdenv.base
  ; workspaces : (string, [ `V1 ] River_workspace.t) Hashtbl.t
  ; windows : (Window.Id.t, Window.t) Hashtbl.t
  ; outputs : (Output.Id.t, Output.t) Hashtbl.t
  ; mutable uninitialized : bool
  ; mutable seats : Seat.t list
  ; mutable window_set : 'layout WindowSet.t
  ; mutable window_manager_proxy : [ `V4 ] River_window_manager.t option
  ; mutable workspace_manager : [ `V1 ] River_workspace_manager.t option
  ; mutable workspace_group : [ `V1 ] River_workspace_group.t option
  ; mutable restart : bool
  ; mutable layer_focus : bool
  ; mutable hovered_window : Window.Id.t option
  ; mutable session_locked : bool
  ; mutable pointer_position : int32 * int32
  }

let create env xkb_bindings_proxy layer_shell_proxy (config : _ Config.t) =
  { config
  ; uninitialized = true
  ; env
  ; xkb_bindings_proxy
  ; layer_shell_proxy
  ; window_manager_proxy = None
  ; workspace_manager = None
  ; workspace_group = None
  ; seats = []
  ; restart = false
  ; layer_focus = false
  ; hovered_window = None
  ; session_locked = false
  ; pointer_position = 0l, 0l
  ; queue = Queue.create ()
  ; windows = Hashtbl.create 10
  ; outputs = Hashtbl.create 10
  ; workspaces = Hashtbl.create 10
  ; window_set = WindowSet.create config.layout config.workspaces
  }
;;

let windows f wm = wm.window_set <- f wm.window_set
let schedule_manage wm f = Queue.add f wm.queue
let get_window window_id wm = Hashtbl.find wm.windows window_id
let get_output output_id wm = Hashtbl.find wm.outputs output_id
let get_workspace tag wm = Hashtbl.get wm.workspaces tag
let get_seat wm = List.hd wm.seats
let add_window (window : Window.t) wm = Hashtbl.add wm.windows window.id window
let add_output (output : Output.t) wm = Hashtbl.add wm.outputs output.id output
let add_seat seat wm = wm.seats <- seat :: wm.seats

let cancel_operation (seat : Seat.t) wm =
  (match seat.operation with
   | None -> ()
   | Some (Resize { window; _ }) ->
     let window = get_window window wm in
     schedule_manage wm (fun () ->
       River_seat.op_end seat.proxy;
       River_window.inform_resize_end window.proxy)
   | Some (Move _) -> schedule_manage wm (fun () -> River_seat.op_end seat.proxy));
  seat.operation <- None
;;

let remove_window (id : Window.Id.t) wm =
  Hashtbl.remove wm.windows id;
  wm.window_set <- WindowSet.remove_window id wm.window_set;
  List.iter wm.seats ~f:(fun (seat : Seat.t) ->
    let w_opt = Option.map Operation.window seat.operation in
    if Option.equal Window.Id.equal w_opt (Some id) then cancel_operation seat wm);
  if Option.equal Window.Id.equal wm.hovered_window (Some id)
  then wm.hovered_window <- None;
  Hashtbl.values wm.windows (fun (window : Window.t) ->
    if Option.equal Window.Id.equal window.parent (Some id) then window.parent <- None)
;;

let remove_output (id : Output.Id.t) wm =
  Hashtbl.remove wm.outputs id;
  wm.window_set <- WindowSet.remove_screen id wm.window_set
;;

let remove_seat (seat : Seat.t) wm =
  wm.seats <- List.remove_one ~eq:Seat.equal seat wm.seats
;;

let is_floating wm window_id = WindowSet.is_floating wm.window_set window_id
let is_tiled wm = Fun.negate (is_floating wm)

let run_queue wm =
  Queue.iter (fun action -> action ()) wm.queue;
  Queue.clear wm.queue
;;

let exit_wm wm =
  let wm_proxy = Option.get_exn_or "" wm.window_manager_proxy in
  River_window_manager.exit_session wm_proxy
;;

let output_of_window wm window_id =
  List.find_map wm.window_set.visible ~f:(fun (screen : _ WindowSet.screen) ->
    let windows = Option.map_or ~default:[] Zipper.to_list screen.workspace.stack in
    if List.mem ~eq:Window.Id.equal window_id windows then Some screen.output else None)
;;

let float_location (window : Window.t) wm =
  let r = window.dimensions in
  let x, y = r.x + (r.w / 2l), r.y + (r.h / 2l) in
  List.find_map wm.window_set.visible ~f:(fun (screen : _ WindowSet.screen) ->
    let output = get_output screen.output wm in
    let is_within = Rect.is_point_within x y output.geometry in
    Option.return_if is_within screen)
;;

let float wm window_id =
  let window = get_window window_id wm in
  float_location window wm
  |> Option.iter (fun WindowSet.{ workspace; output = output_id } ->
    let output = get_output output_id wm in
    let rel = FloatRect.of_rects ~inner:window.dimensions ~outer:output.geometry in
    windows
      WindowSet.(fun ws -> shift_window workspace.tag window.id ws |> float window_id rel)
      wm)
;;

let float_center wm window_id =
  let window = get_window window_id wm in
  match float_location window wm with
  | None -> ()
  | Some screen ->
    let output = get_output screen.output wm in
    let work_fr =
      FloatRect.of_rects ~inner:output.working_geometry ~outer:output.geometry
    in
    let fr = FloatRect.{ work_fr with rw = 0.; rh = 0. } in
    windows (WindowSet.float window_id fr) wm
;;
