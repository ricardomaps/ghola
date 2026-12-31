open ContainersLabels
open Layout

type direction =
  | L
  | R
  | U
  | D
[@@deriving yojson]

type chirality =
  | CW
  | CCW
[@@deriving yojson]

type Message.t += Expand = Tall.Expand | Shrink = Tall.Shrink

let rotate chirality direction =
  match chirality, direction with
  | CW, R -> D
  | CW, D -> L
  | CW, L -> U
  | CW, U -> R
  | CCW, R -> U
  | CCW, U -> L
  | CCW, L -> D
  | CCW, D -> R
;;

let alternate = function
  | CW -> CCW
  | CCW -> CW
;;

let rotate_gen (d, c) = rotate c d, c
let alternate_gen (d, c) = rotate c d, alternate c

let split_rect (r : Rect.t) ratio direction =
  let open Int32 in
  let portion = ratio /. (ratio +. 1.) in
  let share len = of_float (Float.round (to_float len *. portion)) in
  let w1 = share r.w
  and h1 = share r.h in
  let w2 = r.w - w1
  and h2 = r.h - h1 in
  match direction with
  | R -> { r with w = w1 }, { r with x = r.x + w1; w = w2 }
  | L -> { r with x = r.x + w2; w = w1 }, { r with w = w2 }
  | D -> { r with h = h1 }, { r with y = r.y + h1; h = h2 }
  | U -> { r with y = r.y + h2; h = h1 }, { r with h = h2 }
;;

let gen_dwindle step direction chirality ratio rect windows =
  let rec go r state = function
    | [] -> []
    | [ w ] -> [ w, r ]
    | w :: ws ->
      let d, _ = state in
      let cur, rest = split_rect r ratio d in
      (w, cur) :: go rest (step state) ws
  in
  go rect (direction, chirality) windows
;;

let gen_squeeze dir ratio rect windows =
  match List.length windows with
  | 0 -> []
  | n ->
    let sizes = Array.init n ~f:(fun i -> ratio ** float (i + 1)) in
    let totals = Array.make n 0. in
    Array.iteri sizes ~f:(fun i s ->
      totals.(i) <- (s +. if i = 0 then 0. else totals.(i - 1)));
    let ratios =
      List.init ~len:(n - 1) ~f:(fun i ->
        let j = n - 1 - i in
        sizes.(j) /. totals.(j - 1))
    in
    let rec gen r = function
      | [] -> [ r ]
      | x :: xs ->
        let cur, rest = split_rect r x dir in
        cur :: gen rest xs
    in
    List.combine windows (gen rect ratios)
;;

module Dwindle_layout = struct
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives

  type t =
    | Dwindle of direction * chirality * float * float
    | Spiral of direction * chirality * float * float
    | Squeeze of direction * float * float
  [@@deriving yojson]

  let description = function
    | Dwindle _ -> "Dwindle"
    | Spiral _ -> "Spiral"
    | Squeeze _ -> "Squeeze"
  ;;

  let handle_message _wm t msg =
    let change_ratio ratio delta =
      match msg with
      | Expand -> Some (ratio *. delta)
      | Shrink -> Some (ratio /. delta)
      | _ -> None
    in
    match t with
    | Dwindle (d, c, ratio, delta) ->
      change_ratio ratio delta |> Option.map (fun r -> Dwindle (d, c, r, delta))
    | Spiral (d, c, ratio, delta) ->
      change_ratio ratio delta |> Option.map (fun r -> Spiral (d, c, r, delta))
    | Squeeze (d, ratio, delta) ->
      change_ratio ratio delta |> Option.map (fun r -> Squeeze (d, r, delta))
  ;;

  let run_layout _wm (ws : _ WindowSet.workspace) rect =
    match ws.WindowSet.stack with
    | None -> [], None
    | Some s ->
      let windows = Zipper.to_list s in
      let tiles =
        match ws.WindowSet.layout with
        | Dwindle (d, c, ratio, _) -> gen_dwindle alternate_gen d c ratio rect windows
        | Spiral (d, c, ratio, _) -> gen_dwindle rotate_gen d c ratio rect windows
        | Squeeze (d, ratio, _) -> gen_squeeze d ratio rect windows
      in
      tiles, None
  ;;
end

let dwindle ?(dir = R) ?(chirality = CW) ?(ratio = 1.) ?(delta = 1.1) () =
  Layout ((module Dwindle_layout), Dwindle_layout.Dwindle (dir, chirality, ratio, delta))
;;

let spiral ?(dir = L) ?(chirality = CW) ?(ratio = 1.) ?(delta = 1.1) () =
  Layout ((module Dwindle_layout), Dwindle_layout.Spiral (dir, chirality, ratio, delta))
;;

let squeeze ?(dir = D) ?(ratio = 1.) ?(delta = 1.1) () =
  Layout ((module Dwindle_layout), Dwindle_layout.Squeeze (dir, ratio, delta))
;;
