open Containers
open Ppx_yojson_conv_lib.Yojson_conv.Primitives

type 'a t =
  { up : 'a list
  ; focus : 'a
  ; down : 'a list
  }
[@@deriving yojson]

let singleton x = { focus = x; up = []; down = [] }
let to_list stack = List.rev stack.up @ (stack.focus :: stack.down)

let from_list = function
  | [] -> None
  | x :: xs -> Some { focus = x; up = []; down = xs }
;;

let map f stack =
  { up = List.map f stack.up; down = List.map f stack.down; focus = f stack.focus }
;;

let filter_map f stack =
  match List.filter_map f (stack.focus :: stack.down) with
  | focus :: down -> Some { focus; down; up = List.filter_map f stack.up }
  | [] ->
    (match List.filter_map f stack.up with
     | focus :: up -> Some { focus; up; down = [] }
     | [] -> None)
;;

let filter f = filter_map (Option.if_ f)

let pop stack =
  match stack.up, stack.down with
  | [], [] -> stack.focus, None
  | _, focus :: down -> stack.focus, Some { stack with focus; down }
  | focus :: up, _ -> stack.focus, Some { stack with focus; up }
;;

let mirror stack = { stack with up = stack.down; down = stack.up }
let mirrored f stack = mirror stack |> f |> mirror

let focus_master stack =
  match List.rev stack.up with
  | [] -> stack
  | x :: xs -> { focus = x; up = []; down = xs @ (stack.focus :: stack.down) }
;;

let focus_last stack = mirrored focus_master stack

let focus_up stack =
  match stack.up with
  | x :: xs -> { focus = x; up = xs; down = stack.focus :: stack.down }
  | [] -> mirrored focus_master stack
;;

let focus_down stack = mirrored focus_up stack

let swap_up stack =
  match stack.up with
  | x :: xs -> { stack with up = xs; down = x :: stack.down }
  | [] -> { stack with up = List.rev stack.down; down = [] }
;;

let swap_down stack = mirrored swap_up stack
let insert_up x stack = { stack with focus = x; down = stack.focus :: stack.down }
let insert_down x stack = { stack with focus = x; up = stack.focus :: stack.up }
let shift_master stack = { stack with up = []; down = List.rev stack.up @ stack.down }

let swap_master stack =
  match List.rev stack.up with
  | [] -> stack
  | x :: xs -> { stack with up = []; down = xs @ (x :: stack.down) }
;;
