open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open! Containers

type t =
  { cx : float
  ; cy : float
  ; rw : float
  ; rh : float
  }
[@@deriving yojson]

let of_rects ~(inner : Rect.t) ~(outer : Rect.t) =
  let f = Int32.to_float in
  { cx = (f inner.x +. (f inner.w /. 2.) -. f outer.x) /. f outer.w
  ; cy = (f inner.y +. (f inner.h /. 2.) -. f outer.y) /. f outer.h
  ; rw = f inner.w /. f outer.w
  ; rh = f inner.h /. f outer.h
  }
;;

let to_rect (r : Rect.t) rel : Rect.t =
  let open Int32 in
  let f = Int32.to_float in
  let px v = Int32.of_float (Float.round v) in
  let w = px (rel.rw *. f r.w)
  and h = px (rel.rh *. f r.h) in
  let cx = r.x + px (rel.cx *. f r.w) in
  let cy = r.y + px (rel.cy *. f r.h) in
  Rect.{ x = cx - (w / 2l); y = cy - (h / 2l); w; h }
;;
