open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open! Containers
open Int32
open Layout

type border =
  { top : int32
  ; bottom : int32
  ; right : int32
  ; left : int32
  }
[@@deriving yojson]

type Message.t +=
  | Set_screen_spacing of border
  | Set_window_spacing of border
  | Modify_screen_spacing of (border -> border)
  | Modify_window_spacing of (border -> border)
  | Toggle_screen_spacing
  | Toggle_window_spacing

let shrink b (r : Rect.t) : Rect.t =
  { x = r.x + b.left
  ; y = r.y + b.top
  ; w = max 1l (r.w - b.left - b.right)
  ; h = max 1l (r.h - b.top - b.bottom)
  }
;;

module Make (L : Layout.S) = struct
  type t =
    { smart : bool
    ; screen_border : border
    ; screen_enabled : bool
    ; window_border : border
    ; window_enabled : bool
    ; inner : L.t
    }
  [@@deriving yojson]

  let description t = "Spacing " ^ L.description t.inner

  let own t = function
    | Set_screen_spacing b -> Some { t with screen_border = b }
    | Set_window_spacing b -> Some { t with window_border = b }
    | Modify_screen_spacing f -> Some { t with screen_border = f t.screen_border }
    | Modify_window_spacing f -> Some { t with window_border = f t.window_border }
    | Toggle_screen_spacing -> Some { t with screen_enabled = not t.screen_enabled }
    | Toggle_window_spacing -> Some { t with window_enabled = not t.window_enabled }
    | _ -> None
  ;;

  let handle_message wm t msg =
    let t' = own t msg in
    let base = Option.value t' ~default:t in
    match L.handle_message wm base.inner msg with
    | Some inner -> Some { base with inner }
    | None -> t'
  ;;

  let run_layout wm Window_set.({ layout = t; _ } as workspace) rect =
    let rect = if t.screen_enabled then shrink t.screen_border rect else rect in
    let tiles, state = L.run_layout wm { workspace with layout = t.inner } rect in
    let state = Option.map (fun inner -> { t with inner }) state in
    let single =
      match tiles with
      | [ _ ] -> true
      | _ -> false
    in
    let tiles =
      if t.window_enabled && not (t.smart && single)
      then List.map (Pair.map_fst (shrink t.window_border)) tiles
      else tiles
    in
    tiles, state
  ;;
end

let uniform n = { top = n; bottom = n; right = n; left = n }

let spacing_raw
      ~smart
      ~screen_border
      ~screen_enabled
      ~window_border
      ~window_enabled
      (Layout ((module L), l))
  =
  let module M = Make (L) in
  Layout
    ( (module M)
    , { M.smart; screen_border; screen_enabled; window_border; window_enabled; inner = l }
    )
;;

let spacing n =
  spacing_raw
    ~smart:false
    ~screen_border:(uniform n)
    ~screen_enabled:true
    ~window_border:(uniform n)
    ~window_enabled:true
;;

let smart_spacing n =
  spacing_raw
    ~smart:true
    ~screen_border:(uniform n)
    ~screen_enabled:true
    ~window_border:(uniform n)
    ~window_enabled:true
;;
