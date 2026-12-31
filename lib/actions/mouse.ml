open! Proto
open! ContainersLabels

let resize_window ?(edges = Edges.(union bottom right)) window_id (wm : _ Wm.t) =
  let window = Wm.get_window window_id wm in
  let operation =
    Operation.Resize
      { edges; window = window_id; dx = 0l; dy = 0l; start_rect = window.dimensions }
  in
  let seat = Wm.get_seat wm in
  seat.operation <- Some operation;
  River_seat.op_start_pointer seat.proxy;
  River_window.inform_resize_start window.proxy
;;

let move_window window_id wm =
  let seat = Wm.get_seat wm in
  let window = Wm.get_window window_id wm in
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
