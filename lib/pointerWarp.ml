open! ContainersLabels
open! Proto

let pointer_warp ~x ~y (wm : _ Wm.t) =
  let open Int32 in
  match wm.window_set.visible with
  | [] -> ()
  | screen :: rest ->
    let output = Wm.get_output screen.output wm in
    let rect = output.geometry in
    let ratio_x = Int32.(to_float rect.x +. (x *. to_float rect.w)) in
    let ratio_y = Int32.(to_float rect.y +. (y *. to_float rect.h)) in
    let x = Int32.of_float (Float.round ratio_x) in
    let y = Int32.of_float (Float.round ratio_y) in
    let seat = Wm.get_seat wm in
    River_seat.pointer_warp seat.proxy ~x ~y
;;

let warp (wm : _ Wm.t) =
  let x, y = wm.pointer_position in
  let rect =
    wm.window_set.visible
    |> List.find_map ~f:(fun (screen : _ WindowSet.screen) ->
      let output = Wm.get_output screen.output wm in
      let is_within = Rect.is_point_within x y output.geometry in
      Option.return_if is_within output.geometry)
  in
  match rect with
  | None -> ()
  | Some rect ->
    let x = Int32.(to_float (x - rect.x) /. to_float rect.w) in
    let y = Int32.(to_float (y - rect.y) /. to_float rect.h) in
    pointer_warp ~x ~y wm
;;
