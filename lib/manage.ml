open! ContainersLabels
open! Proto
open Wm
open Int32

let set_borders wm window ~focused =
  let Color.{ r; g; b; a } =
    if focused then wm.config.focused_border_color else wm.config.normal_border_color
  in
  let width = Int32.of_int wm.config.border_width in
  River_window.set_borders window ~r ~g ~b ~a ~edges:Edges.all ~width
;;

let manage_operation wm = function
  | Operation.Resize { window = window_id; dx; dy; start_rect; edges } ->
    let resize_delta neg pos d =
      if Edges.contains neg edges then -d else if Edges.contains pos edges then d else 0l
    in
    let w = start_rect.w + resize_delta Edges.left Edges.right dx in
    let h = start_rect.h + resize_delta Edges.top Edges.bottom dy in
    let window = get_window window_id wm in
    window.dimensions <- { window.dimensions with w; h };
    Wm.float wm window_id
  | Operation.Move { window = window_id; _ } -> Wm.float wm window_id
;;

let manage_seat wm (seat : Seat.t) =
  Option.iter (manage_operation wm) seat.operation;
  if wm.session_locked
  then (
    List.iter ~f:River_xkb_binding.disable seat.bindings;
    List.iter ~f:River_pointer_binding.disable seat.pointer_bindings)
  else (
    List.iter ~f:River_xkb_binding.enable seat.bindings;
    List.iter ~f:River_pointer_binding.enable seat.pointer_bindings)
;;

let manage_seats wm = List.iter ~f:(manage_seat wm) wm.seats

let manage_window wm id (window : Window.t) =
  if window.unmanaged
  then (
    if not (WindowSet.window_mem id wm.window_set)
    then wm.window_set <- WindowSet.insert_up id wm.window_set;
    if Window.(has_parent window || is_fixed_sized window)
    then Wm.float_center wm window.id;
    River_window.use_ssd window.proxy;
    wm.config.manage_hook id wm;
    window.unmanaged <- false)
;;

let manage_windows wm = Hashtbl.iter (manage_window wm) wm.windows

let manage_output wm id (output : Output.t) =
  let init_ws group = River_workspace_group.output_add group ~output:output.proxy in
  if output.uninitialized
  then (
    if not (WindowSet.output_mem id wm.window_set)
    then wm.window_set <- WindowSet.add_screen id wm.window_set;
    Option.iter init_ws wm.workspace_group;
    output.uninitialized <- false)
;;

let manage_outputs wm = Hashtbl.iter (manage_output wm) wm.outputs

let layout_screen wm (screen : _ WindowSet.screen) =
  let output = get_output screen.output wm in
  let (Layout.Layout ((module L), state)) = screen.workspace.layout in
  let tiled_stack = Option.bind screen.workspace.stack (Zipper.filter (is_tiled wm)) in
  let tiled_workspace = { screen.workspace with layout = state; stack = tiled_stack } in
  let tiles, new_state = L.run_layout wm tiled_workspace output.working_geometry in
  let floats =
    Option.map_or ~default:[] Zipper.to_list screen.workspace.stack
    |> List.filter ~f:(is_floating wm)
    |> List.map ~f:(fun wid ->
      let rect =
        Window.Id.Map.find wid wm.window_set.floating |> FloatRect.to_rect output.geometry
      in
      wid, rect)
  in
  let screen =
    match new_state with
    | None -> screen
    | Some s ->
      { screen with
        workspace = { screen.workspace with layout = Layout ((module L), s) }
      }
  in
  floats @ tiles, screen
;;

let place wm (window_id, rect) =
  let window = get_window window_id wm in
  let tiled = not (Window.Id.Map.mem window_id wm.window_set.floating) in
  let bw = Int32.of_int wm.config.border_width in
  (* float rects store dimensions without border already *)
  let rect = if tiled then Rect.shrink bw rect else rect in
  let edges = if tiled then Edges.all else Edges.none in
  let width = Int32.max 0l rect.w in
  let height = Int32.max 0l rect.h in
  window.dimensions <- rect;
  River_window.propose_dimensions window.proxy ~width ~height;
  River_node.set_position window.node ~x:rect.x ~y:rect.y;
  River_window.set_tiled window.proxy ~edges;
  set_borders wm window.proxy ~focused:false;
  if tiled then River_node.place_bottom window.node;
  if Window.has_parent window
  then (
    let parent_id = Option.get_exn_or "unreachable" window.parent in
    let parent = Wm.get_window parent_id wm in
    River_node.place_above window.node ~other:parent.node);
  (* hide windows that are still figuring out their dimensions *)
  if width = 0l && height = 0l
  then (
    let output_id = Option.get_exn_or "unreachable" (output_of_window wm window_id) in
    let output = Wm.get_output output_id wm in
    let Rect.{ w; h; _ } = output.working_geometry in
    River_window.set_dimension_bounds window.proxy ~max_width:w ~max_height:h;
    River_window.hide window.proxy)
  else River_window.show window.proxy;
  if WindowSet.is_fullscreen wm.window_set window.id
  then (
    let output_id = Option.get_exn_or "unreachable" (output_of_window wm window.id) in
    let output = Wm.get_output output_id wm in
    River_window.fullscreen window.proxy ~output:output.proxy;
    River_window.inform_fullscreen window.proxy)
  else (
    River_window.exit_fullscreen window.proxy;
    River_window.inform_not_fullscreen window.proxy)
;;

let manage_layout wm =
  let placed, visible =
    List.split_map ~f:(layout_screen wm) wm.window_set.visible |> Pair.map_fst List.concat
  in
  wm.window_set <- { wm.window_set with visible };
  List.iter placed ~f:(place wm);
  Hashtbl.values wm.windows (fun window ->
    let seen = List.mem_assoc ~eq:Window.Id.equal window.id placed in
    if not seen then River_window.hide window.proxy)
;;

let manage_focus wm =
  match wm.window_set.visible with
  | [] -> ()
  | current_screen :: _ ->
    let output = get_output current_screen.output wm in
    River_layer_shell_output.set_default output.layer_shell_proxy;
    (match current_screen.workspace.stack with
     | None -> ()
     | Some { focus; _ } ->
       let window = get_window focus wm in
       set_borders wm window.proxy ~focused:true;
       if is_floating wm focus then River_node.place_top window.node;
       List.iter ~f:(Seat.focus window.proxy) wm.seats)
;;

let manage_workspaces wm =
  let open WindowSet in
  wm.window_set.visible
  |> List.filter_map ~f:(fun s -> get_workspace s.workspace.tag wm)
  |> List.iter ~f:River_workspace.(set_state ~state:State.active);
  wm.window_set.hidden
  |> List.filter_map ~f:(fun w -> get_workspace w.tag wm)
  |> List.iter ~f:River_workspace.(set_state ~state:State.default)
;;

let manage_wm wm =
  if wm.uninitialized
  then (
    Restart.load_state wm;
    wm.uninitialized <- false)
;;

let manage_start wm =
  run_queue wm;
  manage_wm wm;
  manage_seats wm;
  manage_windows wm;
  manage_outputs wm;
  manage_workspaces wm;
  manage_layout wm;
  manage_focus wm
;;

let render_start wm =
  List.filter_map ~f:(fun (s : Seat.t) -> s.operation) wm.seats
  |> List.iter ~f:(function
    | Operation.Move { window = window_id; start_x; start_y; dx; dy } ->
      let window = get_window window_id wm in
      let x = start_x + dx in
      let y = start_y + dy in
      window.dimensions <- { window.dimensions with x; y };
      Wm.float wm window.id;
      River_node.set_position window.node ~x ~y
    | Operation.Resize { window = window_id; start_rect = { x; y; w; h }; edges; _ } ->
      let window = get_window window_id wm in
      let x =
        if Edges.contains Edges.left edges then x + w - window.dimensions.w else x
      in
      let y = if Edges.contains Edges.top edges then y + h - window.dimensions.h else y in
      window.dimensions <- { window.dimensions with x; y };
      Wm.float wm window.id;
      River_node.set_position window.node ~x ~y)
;;
