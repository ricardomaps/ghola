open Common
open Containers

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
    method on_pressed _ = action wm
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
      wm.window_set <- Window_set.remove_screen output.name wm.window_set

    method on_wl_output _ ~name =
      output.name <- name;
      Wm.add_output name output wm;
      if not @@ Window_set.output_mem name wm.window_set
      then Wm.windows (Window_set.add_screen name) wm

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
      Wm.windows (Window_set.focus_window window.identifier) wm

    method on_removed _ =
      Seat.destroy seat;
      wm.seats <- List.remove_one ~eq:Seat.equal seat wm.seats

    method on_pointer_leave proxy = wm.hovered_window <- None

    method on_pointer_enter proxy ~window =
      let (Window window) = user_data window in
      wm.hovered_window <- Some window.identifier;
      if wm.config.focus_follows_mouse
      then Wm.windows (Window_set.focus_window window.identifier) wm

    method on_op_release _ = Manage.cancel_operation seat wm

    method on_op_delta proxy ~dx ~dy =
      Option.iter (Operation.set_delta ~dx ~dy) seat.operation

    method on_wl_seat _ ~name:_ = ()
    method on_pointer_position _ ~x:_ ~y:_ = ()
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
    method on_pointer_resize_requested _ ~seat ~edges = ()
    method on_pointer_move_requested _ ~seat:_ = Wm.float window.identifier wm

    method on_dimensions data ~width ~height =
      window.dimensions <- { window.dimensions with w = width; h = height }

    method on_closed _ =
      Window.destroy window;
      Wm.windows (Window_set.remove_window window.identifier) wm;
      List.iter
        (fun (seat : Seat.t) ->
           let w_opt = Option.map Operation.window seat.operation in
           if Option.equal String.equal w_opt (Some window.identifier)
           then Manage.cancel_operation seat wm)
        wm.seats;
      if Option.equal String.equal wm.hovered_window (Some window.identifier)
      then wm.hovered_window <- None

    method on_unreliable_pid _ ~unreliable_pid:_ = ()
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
        window.parent <- Some parent

    method on_minimize_requested _ = ()
    method on_maximize_requested _ = ()

    method on_identifier data ~identifier =
      window.identifier <- identifier;
      Wm.add_window identifier window wm;
      Wm.defer wm (fun () -> wm.config.manage_hook identifier wm);
      if not @@ Window_set.window_mem identifier wm.window_set
      then Wm.windows (Window_set.insert_up window.identifier) wm

    method on_fullscreen_requested _ ~output:_ = ()
    method on_exit_fullscreen_requested _ = ()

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
      Option.iter (fun window -> action window wm) wm.hovered_window
  end
;;

let get_xkb_binding (wm : _ Wm.t) seat ((modifiers, keysym), action) =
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

let window_manager_handler wm =
  object
    inherit [_] River_window_manager.v4

    method on_unavailable _ =
      Stdlib.print_endline "Error: Another WM is already running";
      Stdlib.exit 1

    method on_window data proxy =
      let window = Window.create proxy ~handler:(window_handler wm) in
      Wm.defer wm (fun () ->
        River_window.use_ssd window.proxy;
        (match window.parent with
         | None -> ()
         | Some parent ->
           Window_set.find_tag parent.identifier wm.window_set
           |> Option.iter (fun parent_tag ->
             Wm.windows (Window_set.shift_window parent_tag window.identifier) wm));
        if Window.has_parent window || Window.is_fixed_sized window
        then Wm.windows (Window_set.float window.identifier) wm)

    method on_seat _ proxy =
      let keys = List.map (get_xkb_binding wm proxy) (wm.config.keys wm.config) in
      let pointer_bindings =
        List.map (get_pointer_binding wm proxy) wm.config.pointer_bindings
      in
      let shell_proxy =
        River_layer_shell.get_seat
          wm.layer_shell_proxy
          (shell_seat_handler wm)
          ~seat:proxy
      in
      let seat = Seat.create proxy ~keys ~pointer_bindings ~shell_proxy in
      Wm.add_seat seat wm;
      Wm.defer wm (fun () ->
        List.iter River_xkb_binding.enable seat.bindings;
        List.iter River_pointer_binding.enable seat.pointer_bindings);
      Wayland.Proxy.Handler.attach proxy (seat_handler wm seat)

    method on_output _ proxy =
      let layer_shell_proxy =
        River_layer_shell.get_output
          wm.layer_shell_proxy
          ~output:proxy
          (shell_output_handler wm proxy)
      in
      let output = Output.create proxy layer_shell_proxy in
      Wayland.Proxy.Handler.attach proxy (output_handler wm output)

    method on_render_start proxy =
      Manage.render_start wm;
      River_window_manager.render_finish proxy

    method on_manage_start proxy =
      Manage.manage_start wm;
      River_window_manager.manage_finish proxy

    method on_finished _ =
      let open Directories in
      if wm.restart then Unix.execv bin_file_name [| bin_file_name |] else Stdlib.exit 0

    method on_session_unlocked _ = ()
    method on_session_locked _ = ()
  end
;;
