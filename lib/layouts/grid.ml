open Containers
open Layout

(* i got this from xmonad but in ocaml there's prob a better way to do this *)
let chop n m =
  let open Int32 in
  let n = of_int n in
  let k = m / n in
  let first = m - k * (n - 1l) in
  (0l, first) :: List.init (to_int (n - 1l)) (fun i -> first + (k * of_int i), k)
 ;;

let arrange aspect (r : Rect.t) windows =
  let nwins = List.length windows in
  if nwins = 0
  then []
  else (
    let ratio = Int.to_float nwins *. Int32.to_float r.w /. (Int32.to_float r.h *. aspect) in
    let ncols = max 1 Float.(to_int @@ min (of_int nwins) (round (sqrt ratio))) in
    let mincs = max 1 (nwins / ncols) in
    let extrs = nwins - (ncols * mincs) in
    let xcoords = chop ncols r.w in
    let ycoords = chop mincs r.h in
    let ycoords' = chop (mincs + 1) r.h in
    let xbase, xext = List.take_drop (ncols - extrs) xcoords in
    let combine ys xs =
      let open Int32 in
      List.flat_map
        (fun (x, w) ->
          List.map
            (fun (y, h) -> (Rect.{ x = r.x + x; y = r.y + y; w; h }))
            ys)
        xs
    in
    let rects = combine ycoords xbase @ combine ycoords' xext in
    List.combine_shortest rects windows)
;;

module Grid_layout = struct
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives
  type t = float [@@deriving yojson]

  let description f = "Grid " ^ Float.to_string f
  let handle_message _wm _t _msg = None

  let run_layout _wm (ws : _ Window_set.workspace) rect =
    match ws.stack with
    | None -> [], None
    | Some s -> arrange ws.layout rect (Zipper.to_list s), None
  ;;
end

let grid ~aspect = Layout ((module Grid_layout), aspect)
