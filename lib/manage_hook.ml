open Containers

type 'a t = string -> Layout.t Wm.t -> 'a

let return x = fun _ _ -> x
let map f q = fun window wm -> f (q window wm)
let map2 f a b = fun w wm -> f (a w wm) (b w wm)
let bind q f = fun w wm -> f (q w wm) w wm
let both a b = map2 (fun x y -> x, y) a b
let join qq = fun w wm -> qq w wm w wm

let app_id : string t =
  fun window_id wm ->
  let window = Wm.get_window window_id wm in
  Option.get_or ~default:"" window.app_id
;;

let title : string t =
  fun window_id wm ->
  let window = Wm.get_window window_id wm in
  Option.get_or ~default:"" window.title
;;


let is query s = map (String.equal s) query
let contains query sub = map (fun v -> String.mem ~sub v) query
let not query = map not query
let all queries = fun window wm -> List.for_all (fun query -> query window wm) queries
let any queries = fun window wm -> List.exists (fun query -> query window wm) queries
let always : bool t = return true
let nop : unit t = return ()

let compose hook1 hook2 =
  fun window wm ->
  hook1 window wm;
  hook2 window wm
;;

let compose_all hooks = List.fold_left compose nop hooks
let when_ query hook = fun window wm -> if query window wm then hook window wm
let do_float : unit t = fun window_id wm -> Wm.windows (Window_set.float window_id) wm

let do_float_rect rect : unit t =
  fun window_id wm -> Wm.windows (Window_set.float window_id ~rel:rect) wm
;;

let will_float window_id wm = Wm.is_floating window_id wm
let do_tile window_id = Wm.windows (Window_set.tile window_id)
let do_shift tag = fun window wm -> Wm.windows (Window_set.shift_window tag window) wm
let do_f f = fun _ wm -> Wm.windows f wm

(* type position = Master | End | Above | Below *)
(* type focus = Newer | Older *)

(* let insert_down w ws = Window_set.swap_down (Window_set.insert_up w ws) *)

(* let viewing_ws w f ws = *)
  (* match Window_set.workspace_tag_of_window w ws with *)
  (* | None -> ws *)
  (* | Some tag -> *)
    (* let current = Window_set.current_tag ws in *)
    (* ws |> Window_set.view tag |> f |> Window_set.view current *)
(* ;; *)

(* let insert_position pos foc : unit t = *)
  (* fun w wm -> *)
  (* let ins ws = *)
    (* let place = *)
      (* match pos with *)
      (* | Master -> fun ws -> Window_set.insert_up w (Window_set.focus_master ws) *)
      (* | End -> fun ws -> insert_down w (Window_set.modify' focus_last ws) *)
      (* | Above -> Window_set.insert_up w *)
      (* | Below -> insert_down w *)
    (* in *)
    (* let previously_focused = Window_set.focused_window ws in *)
    (* let ws' = place ws in *)
    (* match previously_focused with *)
    (* | Some p -> Window_set.focus_window p ws' *)
    (* | None -> ws' *)
  (* in *)
  (* let update_focus ws = *)
    (* match foc with *)
    (* | Older -> ws *)
    (* | Newer -> Window_set.focus_window w ws *)
  (* in *)
  (* Wm.windows *)
    (* (viewing_ws w (fun ws -> ws |> Window_set.delete' w |> ins |> update_focus)) *)
    (* wm *)
(* ;; *)

let first_match rules =
  fun window wm ->
  match List.find_opt (fun (query, _) -> query window wm) rules with
  | Some (_, hook) -> hook window wm
  | None -> ()
;;

module Infix = struct
  let ( ==> ) = when_
  let ( +> ) = compose
  let ( =? ) query str = is query str
  let ( =~ ) query substr = contains query substr
  let ( && ) query1 query2 = fun w wm -> query1 w wm && query2 w wm
  let ( || ) query1 query2 = fun w wm -> query1 w wm || query2 w wm
  let ( >>= ) = bind
  let ( >|= ) q f = map f q
end

module Syntax = struct
  let ( let+ ) q f = map f q
  let ( and+ ) = both
  let ( let* ) = bind
  let ( and* ) = both
end
