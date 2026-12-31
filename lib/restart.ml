open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open! ContainersLabels
open! Proto
open Layout

type Message.t +=
  | Restore of (Window.Id.t -> Window.Id.t option) * (Output.Id.t -> Output.Id.t option)

type snapshot =
  { window_ids : (Window.Id.t * string) list
  ; output_ids : (Output.Id.t * int32) list
  ; window_set : Layout.t WindowSet.t
  }

let yojson_of_layout (Layout ((module L), l)) = L.yojson_of_t l

let layout_of_yojson layout json =
  let (Layout ((module L), _)) = layout in
  try Layout ((module L), L.t_of_yojson json) with
  | _ -> layout
;;

let yojson_of_snapshot snapshot =
  `Assoc
    [ "window_ids", [%yojson_of: (Window.Id.t * string) list] snapshot.window_ids
    ; "output_ids", [%yojson_of: (Output.Id.t * int32) list] snapshot.output_ids
    ; "window_set", WindowSet.yojson_of_t yojson_of_layout snapshot.window_set
    ]
;;

let snapshot_of_yojson ~layout json =
  let member name = Yojson.Safe.Util.member name json in
  { window_ids = [%of_yojson: (Window.Id.t * string) list] (member "window_ids")
  ; output_ids = [%of_yojson: (Output.Id.t * int32) list] (member "output_ids")
  ; window_set = WindowSet.t_of_yojson (layout_of_yojson layout) (member "window_set")
  }
;;

let create (wm : _ Wm.t) =
  { window_ids = Hashtbl.map_list (fun id (w : Window.t) -> id, w.identifier) wm.windows
  ; output_ids = Hashtbl.map_list (fun id (o : Output.t) -> id, o.wl_output) wm.outputs
  ; window_set = wm.window_set
  }
;;

let restore_window_set new_window_id new_output_id (window_set : _ WindowSet.t) =
  let restore_workspace (ws : _ WindowSet.workspace) =
    let stack = Option.bind ws.stack (Zipper.filter_map new_window_id) in
    { ws with stack }
  in
  let removed_outputs =
    window_set.visible
    |> List.filter_map ~f:(fun (screen : _ WindowSet.screen) ->
      if Option.is_none (new_output_id screen.output) then Some screen.output else None)
  in
  let floating =
    Window.Id.Map.bindings window_set.floating
    |> List.filter_map ~f:(fun (id, rect) ->
      new_window_id id |> Option.map (Fun.flip Pair.make rect))
    |> Window.Id.Map.of_list
  in
  let fullscreen = Window.Id.Set.filter_map new_window_id window_set.fullscreen in
  removed_outputs
  |> List.fold_right ~f:WindowSet.remove_screen ~init:window_set
  |> WindowSet.map_workspaces restore_workspace
  |> fun ws -> { ws with floating; fullscreen }
;;

let restore (wm : _ Wm.t) snapshot =
  let find_window identifier =
    Hashtbl.to_seq_values wm.windows
    |> Seq.find_map (fun (w : Window.t) ->
      Option.return_if (String.equal w.identifier identifier) w.id)
  in
  let window_id_map =
    snapshot.window_ids
    |> Window.Id.Map.of_list
    |> Window.Id.Map.filter_map (fun _ -> find_window)
  in
  let find_output name =
    Hashtbl.to_seq_values wm.outputs
    |> Seq.find_map (fun (o : Output.t) ->
      Option.return_if (Int32.equal o.wl_output name) o.id)
  in
  let output_id_map =
    snapshot.output_ids
    |> Output.Id.Map.of_list
    |> Output.Id.Map.filter_map (fun _ -> find_output)
  in
  let new_window_id old_id = Window.Id.Map.find_opt old_id window_id_map in
  let new_output_id old_id = Output.Id.Map.find_opt old_id output_id_map in
  wm.window_set <- restore_window_set new_window_id new_output_id snapshot.window_set;
  LayoutOps.broadcast_message (Restore (new_window_id, new_output_id)) wm
;;

let save_state (wm : _ Wm.t) =
  create wm |> yojson_of_snapshot |> Yojson.Safe.to_file Directories.state_file_name
;;

let load_state (wm : _ Wm.t) =
  try
    Yojson.Safe.from_file Directories.state_file_name
    |> snapshot_of_yojson ~layout:wm.config.layout
    |> restore wm;
    Unix.unlink Directories.state_file_name
  with
  | _ -> ()
;;
