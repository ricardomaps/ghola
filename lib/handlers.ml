open Proto
open ContainersLabels

type 'a user_data =
  | Window : Window.t -> [ `River_window_v1 ] user_data
  | Output : Output.t -> [ `River_output_v1 ] user_data

type ('a, 'role) Wayland.S.user_data +=
  | User_data : 'a user_data -> ('a, [ `Client ]) Wayland.S.user_data

let user_data (proxy : ('a, _, 'role) Wayland.Proxy.t) : 'a user_data =
  match Wayland.Proxy.user_data proxy with
  | User_data x -> x
  | Wayland.S.No_data -> Fmt.failwith "No data attached to %a!" Wayland.Proxy.pp proxy
  | _ -> Fmt.failwith "Unexpected data attached to %a!" Wayland.Proxy.pp proxy
;;

let xkb_binding_handler wm action =
  object
    inherit [_] River_xkb_binding.v2
    method bind_version = `V2
    method on_pressed _ = Wm.schedule_manage wm (fun () -> action wm)
    method on_stop_repeat id = ()
    method on_released id = ()
  end
;;

let output_handler (wm : _ Wm.t) output =
  object
    inherit [_] River_output.v4
    method bind_version = `V4
    method user_data = User_data (Output output)

    method on_removed _ =
      Output.destroy output;
      Wm.remove_output output.id wm

    method on_wl_output _ ~name = output.wl_output <- name

    method on_position data ~x ~y =
      output.geometry <- { output.geometry with x; y };
      output.working_geometry <- output.geometry

    method on_dimensions data ~width ~height =
      output.geometry <- { output.geometry with w = width; h = height };
      output.working_geometry <- output.geometry
  end
;;

let shell_output_handler wm output_proxy =
  object
    inherit [_] River_layer_shell_output.v1

    method on_non_exclusive_area _ ~x ~y ~width ~height =
      let (Output output) = user_data output_proxy in
      output.working_geometry <- { x; y; w = width; h = height }
  end
;;

let seat_handler (wm : _ Wm.t) seat =
  object
    inherit [_] River_seat.v4
    method bind_version = `V4

    method on_window_interaction proxy ~window =
      let (Window window) = user_data window in
      Wm.windows (WindowSet.focus_window window.id) wm

    method on_removed _ =
      Seat.destroy seat;
      Wm.remove_seat seat wm

    method on_pointer_leave proxy = wm.hovered_window <- None

    method on_pointer_enter proxy ~window =
      let (Window window) = user_data window in
      wm.hovered_window <- Some window.id;
      if wm.config.focus_follows_mouse
      then Wm.windows (WindowSet.focus_window window.id) wm

    method on_op_release _ = Wm.cancel_operation seat wm

    method on_op_delta proxy ~dx ~dy =
      Option.iter (Operation.set_delta ~dx ~dy) seat.operation

    method on_wl_seat _ ~name = seat.wl_seat <- name
    method on_pointer_position _ ~x ~y = wm.pointer_position <- x, y
    method on_shell_surface_interaction _ ~shell_surface:_ = ()
  end
;;

let shell_seat_handler (wm : _ Wm.t) =
  object
    inherit [_] River_layer_shell_seat.v1
    method on_focus_none _ = wm.layer_focus <- false
    method on_focus_exclusive _ = wm.layer_focus <- true
    method on_focus_non_exclusive _ = wm.layer_focus <- true
  end
;;

let window_handler wm window =
  object
    inherit [_] River_window.v4
    method bind_version = `V4
    method user_data = User_data (Window window)

    method on_pointer_resize_requested _ ~seat:_ ~edges =
      Wm.schedule_manage wm (fun () -> Actions.Mouse.resize_window ~edges window.id wm)

    method on_pointer_move_requested _ ~seat:_ =
      Wm.schedule_manage wm (fun () -> Actions.Mouse.move_window window.id wm)

    method on_dimensions _ ~width ~height =
      window.dimensions <- { window.dimensions with w = width; h = height };
      if not @@ WindowSet.is_fullscreen wm.window_set window.id
      then (
        let dimensions =
          let open Option in
          let* fr = Window.Id.Map.find_opt window.id wm.window_set.floating in
          let* screen = Wm.float_location window wm in
          let output = Wm.get_output screen.output wm in
          let rw = Int32.(to_float width /. to_float output.geometry.w) in
          let rh = Int32.(to_float height /. to_float output.geometry.h) in
          let fr = { fr with rw; rh } in
          return (fr, FloatRect.to_rect output.geometry fr)
        in
        match dimensions with
        | None -> ()
        | Some (fr, rect) ->
          Wm.windows (WindowSet.float window.id fr) wm;
          window.dimensions <- rect)

    method on_closed _ =
      Window.destroy window;
      Wm.remove_window window.id wm

    method on_unreliable_pid _ ~unreliable_pid =
      window.unreliable_pid <- Some unreliable_pid

    method on_unmaximize_requested _ = ()
    method on_title data ~title = window.title <- title
    method on_show_window_menu_requested _ ~x ~y = ()
    method on_presentation_hint _ ~hint = ()
    method on_decoration_hint _ ~hint = ()
    method on_app_id data ~app_id = window.app_id <- app_id

    method on_parent _ ~parent =
      match parent with
      | None -> ()
      | Some parent_proxy ->
        let (Window parent) = user_data parent_proxy in
        window.parent <- Some parent.id

    method on_minimize_requested _ = ()
    method on_maximize_requested _ = ()
    method on_identifier data ~identifier = window.identifier <- identifier

    method on_fullscreen_requested _ ~output =
      Option.map user_data output
      |> Option.flat_map (fun (Output o) -> WindowSet.lookup_workspace o.id wm.window_set)
      |> Option.iter (fun tag -> Wm.windows (WindowSet.shift_window tag window.id) wm);
      Wm.windows (WindowSet.fullscreen window.id) wm

    method on_exit_fullscreen_requested _ =
      print_endline "exit fullscreen";
      Wm.windows (WindowSet.unfullscreen window.id) wm

    method on_dimensions_hint _ ~min_width ~min_height ~max_width ~max_height =
      window.min_width <- min_width;
      window.max_width <- max_width;
      window.min_height <- min_height;
      window.max_height <- max_height
  end
;;

let pointer_binding_handler (wm : _ Wm.t) action =
  object
    inherit [_] River_pointer_binding.v4
    method on_released data = ()

    method on_pressed data =
      match wm.hovered_window with
      | None -> ()
      | Some window -> Wm.schedule_manage wm (fun () -> action window wm)
  end
;;

let get_xkb_binding (wm : _ Wm.t) seat (modifiers, keysym) action =
  let keysym = Int32.of_int @@ Xkbcommon.Keysym.to_int keysym in
  let handler = xkb_binding_handler wm action in
  River_xkb_bindings.get_xkb_binding
    wm.xkb_bindings_proxy
    handler
    ~seat
    ~modifiers
    ~keysym
;;

let get_pointer_binding wm seat_proxy ((modifiers, button), action) =
  let button = Button.to_int32 button in
  let handler = pointer_binding_handler wm action in
  River_seat.get_pointer_binding seat_proxy handler ~modifiers ~button
;;

let manage_operation wm = function
  | Operation.Resize { window = window_id; dx; dy; start_rect; edges } ->
    let open Int32 in
    let resize_delta neg pos d =
      if Edges.contains neg edges then -d else if Edges.contains pos edges then d else 0l
    in
    let w = start_rect.w + resize_delta Edges.left Edges.right dx in
    let h = start_rect.h + resize_delta Edges.top Edges.bottom dy in
    let window = Wm.get_window window_id wm in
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

let manage_window (wm : _ Wm.t) id (window : Window.t) =
  if window.unmanaged
  then (
    window.unmanaged <- false;
    River_window.use_ssd window.proxy;
    if not (WindowSet.window_mem id wm.window_set)
    then (
      wm.window_set <- WindowSet.insert_up id wm.window_set;
      if Window.(has_parent window || is_fixed_sized window)
      then Wm.float_center wm window.id;
      wm.config.manage_hook id wm))
;;

let manage_windows wm = Hashtbl.iter (manage_window wm) wm.windows

let manage_output (wm : _ Wm.t) id (output : Output.t) =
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
  match screen.workspace.stack with
  | None -> [], screen
  | Some stack ->
    let output = Wm.get_output screen.output wm in
    let (Layout.Layout ((module L), state)) = screen.workspace.layout in
    let tiled_stack = Zipper.filter (WindowSet.is_tiled wm.window_set) stack in
    let tiled_workspace = { screen.workspace with layout = state; stack = tiled_stack } in
    let tiles, new_state = L.run_layout wm tiled_workspace output.working_geometry in
    let shrink_border (wid, rect) = wid, Rect.shrink wm.config.border_width rect in
    let tiles = List.map ~f:shrink_border tiles in
    let floats =
      Zipper.to_list stack
      |> List.filter ~f:(WindowSet.is_floating wm.window_set)
      |> List.map ~f:(fun wid ->
        let rect =
          Window.Id.Map.find wid wm.window_set.floating
          |> FloatRect.to_rect output.geometry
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

let output_exn wm (window : Window.t) =
  let output_id = Option.get_exn_or "unreachable" (Wm.output_of_window wm window.id) in
  Wm.get_output output_id wm
;;

let show_fullscreen wm (window : Window.t) =
  window.hidden <- false;
  let output = output_exn wm window in
  River_window.fullscreen window.proxy ~output:output.proxy;
  River_window.inform_fullscreen window.proxy
;;

let set_floating wm (window : Window.t) =
  let open Int32 in
  River_window.set_tiled window.proxy ~edges:Edges.none;
  if window.dimensions.w = 0l && window.dimensions.h = 0l
  then (
    let Rect.{ w; h; _ } = (output_exn wm window).working_geometry in
    River_window.set_dimension_bounds window.proxy ~max_width:w ~max_height:h)
;;

let set_tiled (window : Window.t) =
  River_window.set_tiled window.proxy ~edges:Edges.all;
  River_node.place_bottom window.node
;;

let set_borders (wm : _ Wm.t) (window : Window.t) ~focused =
  let Color.{ r; g; b; a } =
    if focused then wm.config.focused_border_color else wm.config.normal_border_color
  in
  let width = wm.config.border_width in
  River_window.set_borders window.proxy ~r ~g ~b ~a ~edges:Edges.all ~width
;;

let show_normal wm (window : Window.t) (rect : Rect.t) =
  window.hidden <- false;
  River_window.exit_fullscreen window.proxy;
  River_window.inform_not_fullscreen window.proxy;
  let width = Int32.max 0l rect.w in
  let height = Int32.max 0l rect.h in
  window.dimensions <- { rect with w = width; h = height };
  River_window.propose_dimensions window.proxy ~width ~height;
  (* normal border color, later overridden for the focused window *)
  set_borders wm window ~focused:false;
  if WindowSet.is_floating wm.window_set window.id
  then set_floating wm window
  else set_tiled window
;;

let layout_window (wm : _ Wm.t) rects (window : Window.t) =
  let fullscreen =
    WindowSet.is_fullscreen wm.window_set window.id
    && WindowSet.is_screen_focus window.id wm.window_set
  in
  match List.assoc_opt ~eq:Window.Id.equal window.id rects with
  | _ when fullscreen -> show_fullscreen wm window
  | Some rect -> show_normal wm window rect
  | None -> window.hidden <- true
;;

let manage_layout wm =
  let placed, visible =
    List.split_map ~f:(layout_screen wm) wm.window_set.visible |> Pair.map_fst List.concat
  in
  wm.window_set <- { wm.window_set with visible };
  Hashtbl.values wm.windows (layout_window wm placed)
;;

let manage_focus (wm : _ Wm.t) =
  match wm.window_set.visible with
  | [] -> ()
  | current_screen :: _ ->
    let output = Wm.get_output current_screen.output wm in
    River_layer_shell_output.set_default output.layer_shell_proxy;
    (match current_screen.workspace.stack with
     | None -> ()
     | Some { focus; _ } ->
       let window = Wm.get_window focus wm in
       set_borders wm window ~focused:true;
       if WindowSet.is_floating wm.window_set focus then River_node.place_top window.node;
       List.iter wm.seats ~f:(fun (seat : Seat.t) ->
         River_seat.focus_window seat.proxy ~window:window.proxy))
;;

let manage_workspaces (wm : _ Wm.t) =
  let open WindowSet in
  wm.window_set.visible
  |> List.filter_map ~f:(fun s -> Wm.get_workspace s.workspace.tag wm)
  |> List.iter ~f:River_workspace.(set_state ~state:State.active);
  wm.window_set.hidden
  |> List.filter_map ~f:(fun w -> Wm.get_workspace w.tag wm)
  |> List.iter ~f:River_workspace.(set_state ~state:State.default)
;;

let workspace_group_handler () =
  object
    inherit [_] River_workspace_group.v1
    method on_create_workspace_requested _ ~name:_ = ()
  end
;;

let workspace_handler wm workspace =
  object
    inherit [_] River_workspace.v1
    method on_remove_requested _ = ()
    method on_deactivate_requested _ = ()
    method on_assign_requested _ ~group:_ = ()
    method on_activate_requested _ = Wm.windows (WindowSet.view workspace) wm
  end
;;

let init_workspaces (wm : _ Wm.t) =
  let manager = Option.get_exn_or "" wm.workspace_manager in
  let capabilities = River_workspace.Capabilities.activate in
  let group =
    let handler = workspace_group_handler () in
    River_workspace_manager.create_workspace_group manager ~capabilities handler
  in
  wm.workspace_group <- Some group;
  WindowSet.workspaces wm.window_set
  |> List.iter ~f:(fun (workspace : _ WindowSet.workspace) ->
    let handler = workspace_handler wm workspace.tag in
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

let manage_wm (wm : _ Wm.t) =
  if wm.uninitialized
  then (
    Restart.load_state wm;
    init_workspaces wm;
    wm.uninitialized <- false)
;;

let render_window (wm : _ Wm.t) (window : Window.t) =
  if window.hidden then River_window.hide window.proxy else River_window.show window.proxy;
  River_node.set_position window.node ~x:window.dimensions.x ~y:window.dimensions.y;
  if Window.has_parent window
  then (
    let parent_id = Option.get_exn_or "unreachable" window.parent in
    let parent = Wm.get_window parent_id wm in
    River_node.place_above window.node ~other:parent.node)
;;

let render_operation wm operation =
  let open Int32 in
  match operation with
  | Operation.Move { window = window_id; start_x; start_y; dx; dy } ->
    let window = Wm.get_window window_id wm in
    let x = start_x + dx in
    let y = start_y + dy in
    window.dimensions <- { window.dimensions with x; y };
    Wm.float wm window.id;
    River_node.set_position window.node ~x ~y
  | Operation.Resize { window = window_id; start_rect = { x; y; w; h }; edges; _ } ->
    let window = Wm.get_window window_id wm in
    let x = if Edges.contains Edges.left edges then x + w - window.dimensions.w else x in
    let y = if Edges.contains Edges.top edges then y + h - window.dimensions.h else y in
    window.dimensions <- { window.dimensions with x; y };
    Wm.float wm window.id;
    River_node.set_position window.node ~x ~y
;;

let window_manager_handler wm =
  object
    inherit [_] River_window_manager.v4

    method on_unavailable _ =
      Stdlib.print_endline "Error: Another WM is already running";
      Stdlib.exit 1

    method on_window _ proxy =
      let window = Window.create proxy in
      Wayland.Proxy.Handler.attach proxy (window_handler wm window);
      Wm.add_window window wm

    method on_seat _ proxy =
      let keys =
        wm.config.keys wm.config
        |> Hashtbl.of_list
        |> Hashtbl.map_list (get_xkb_binding wm proxy)
      in
      let pointer_bindings =
        List.map ~f:(get_pointer_binding wm proxy) wm.config.pointer_bindings
      in
      let shell_proxy =
        River_layer_shell.get_seat
          wm.layer_shell_proxy
          (shell_seat_handler wm)
          ~seat:proxy
      in
      let seat = Seat.create proxy ~keys ~pointer_bindings ~shell_proxy in
      Wayland.Proxy.Handler.attach proxy (seat_handler wm seat);
      Wm.add_seat seat wm

    method on_output _ proxy =
      let layer_shell_proxy =
        River_layer_shell.get_output
          wm.layer_shell_proxy
          ~output:proxy
          (shell_output_handler wm proxy)
      in
      let output = Output.create proxy layer_shell_proxy in
      Wayland.Proxy.Handler.attach proxy (output_handler wm output);
      Wm.add_output output wm

    method on_render_start proxy =
      List.filter_map ~f:(fun (s : Seat.t) -> s.operation) wm.seats
      |> List.iter ~f:(render_operation wm);
      Hashtbl.values wm.windows (render_window wm);
      River_window_manager.render_finish proxy

    method on_manage_start proxy =
      Wm.run_queue wm;
      manage_wm wm;
      manage_seats wm;
      manage_windows wm;
      manage_outputs wm;
      manage_workspaces wm;
      manage_layout wm;
      manage_focus wm;
      River_window_manager.manage_finish proxy

    method on_finished _ =
      let open Directories in
      if wm.restart then Unix.execv bin_file_name [| bin_file_name |] else Stdlib.exit 0

    method on_session_unlocked _ = wm.session_locked <- false
    method on_session_locked _ = wm.session_locked <- true
  end
;;
