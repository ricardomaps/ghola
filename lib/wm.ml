open! Common
open! Containers
open Int32

type 'layout t =
  { config : ('layout t, 'layout) Config.t
  ; xkb_bindings_proxy : [ `V2 ] River_xkb_bindings.t
  ; window_manager_proxy : [ `V4 ] River_window_manager.t Lazy.t
  ; layer_shell_proxy : [ `V1 ] River_layer_shell.t
  ; queue : (unit -> unit) Queue.t
  ; env : Eio_unix.Stdenv.base
  ; mutable workspace_manager : [ `V1 ] River_workspace_manager.t option
  ; mutable workspace_group : [ `V1 ] River_workspace_group.t option
  ; mutable restart : bool
  ; mutable window_set : 'layout Window_set.t
  ; mutable seats : Seat.t list
  ; mutable windows : Window.t StringMap.t
  ; mutable outputs : Output.t Int32Map.t
  ; mutable workspaces : [ `V1 ] River_workspace.t StringMap.t
  ; mutable layer_focus : bool
  ; mutable hovered_window : Window_set.window_id option
  }

let create
      window_set
      env
      window_manager_proxy
      xkb_bindings_proxy
      layer_shell_proxy
      (config : _ Config.t)
  =
  { config
  ; env
  ; window_set
  ; window_manager_proxy
  ; xkb_bindings_proxy
  ; layer_shell_proxy
  ; workspace_manager = None
  ; workspace_group = None
  ; restart = false
  ; windows = StringMap.empty
  ; outputs = Int32Map.empty
  ; workspaces = StringMap.empty
  ; queue = Queue.create ()
  ; seats = []
  ; layer_focus = false
  ; hovered_window = None
  }
;;

let windows f wm = wm.window_set <- f wm.window_set

let get_window window_id wm =
  let window =
    StringMap.get window_id wm.windows
    |> Option.get_exn_or ("No window under identifier " ^ window_id)
  in
  window
;;

let get_output output_name wm =
  let output =
    Int32Map.get output_name wm.outputs
    |> Option.get_exn_or ("No output under name " ^ Int32.to_string output_name)
  in
  output
;;

let add_window (window: Window.t) wm =
  wm.windows <- StringMap.add window.identifier window wm.windows;
  if not (Window_set.window_mem window.identifier wm.window_set)
  then windows (Window_set.insert_up window.identifier) wm;
  wm.config.manage_hook window.identifier wm

let add_output (output: Output.t) wm =
  wm.outputs <- Int32Map.add output.name output wm.outputs;
  Option.iter (fun group -> River_workspace_group.output_add group ~output:output.proxy)
    wm.workspace_group;
  if not @@ Window_set.output_mem output.name wm.window_set
  then windows (Window_set.add_screen output.name) wm

let is_floating wm window_id = StringMap.mem window_id wm.window_set.floating
let is_tiled wm = Fun.negate (is_floating wm)
let defer wm f = Queue.add f wm.queue

let run_queue wm =
  Queue.iter (fun action -> action ()) wm.queue;
  Queue.clear wm.queue
;;

let add_seat seat wm =
  wm.seats <- wm.seats @ [ seat ];
  List.iter River_xkb_binding.enable seat.bindings;
  List.iter River_pointer_binding.enable seat.pointer_bindings
  
let screen_at x y wm =
  wm.window_set.visible
  |> List.find_opt (fun (screen : _ Window_set.screen) ->
    let output =
      Option.get_exn_or "No such output" (Int32Map.get screen.output wm.outputs)
    in
    Rect.is_point_within x y output.geometry)
;;

let float window_id wm =
  match wm.window_set.visible with
  | [] -> ()
  | current :: _ ->
    let window = get_window window_id wm in
    let d = window.dimensions in
    let screen =
      Option.value ~default:current (screen_at (d.x + (d.w / 2l)) (d.y + (d.h / 2l)) wm)
    in
    let output = get_output screen.output wm in
    let float_rect = Floating_rect.of_rects ~inner:d ~outer:output.geometry in
    windows
      (fun ws ->
         Window_set.shift_window screen.workspace.tag window_id ws
         |> Window_set.float window_id ~rel:float_rect)
      wm
;;

let tile_window wm =
  Window_set.focused_window wm.window_set
  |> Option.iter (fun w -> windows (Window_set.tile w) wm)
;;

let float_window wm =
  Window_set.focused_window wm.window_set |> Option.iter (fun w -> float w wm)
;;

let fullscreen_window wm =
  Window_set.focused_window wm.window_set
  |> Option.iter (fun w -> windows (fun ws ->
    if Window_set.is_fullscreen ws w then
      Window_set.unfullscreen w ws
    else
      Window_set.fullscreen w ws) wm)

let seat wm = List.hd wm.seats

let exit_wm wm =
  let (lazy wm_proxy) = wm.window_manager_proxy in
  River_window_manager.exit_session wm_proxy
;;
