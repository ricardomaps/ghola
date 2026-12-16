open Layout

type Message.t += Shrink = Tall.Shrink | Expand = Tall.Expand

module Layout = struct
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives
  type t =
    { slave : Window_set.window_id option
    ; delta : float  
    ; split : float
    }
  [@@deriving yojson]

  let description _ = "Two Pane"

  let focused_master t ~focus ~down rect =
    let left, right = Rect.split_horizontally_by t.split rect in
    match down with
    | [] -> [ rect, focus ], Some { t with slave = None }
    | next :: _ ->
      (match t.slave with
       | Some win when List.mem win down && focus <> win ->
         [ left, focus; right, win ], None
       | Some _ | None ->
         [ left, focus; right, next ], Some { t with slave = Some next })
  ;;

  let focused_slave t ~focus ~master rect =
    let left, right = Rect.split_horizontally_by t.split rect in
    [ left, master; right, focus ], Some { t with slave = Some focus }
  ;;

  let run_layout _wm (ws : t Window_set.workspace) rect =
    let t = ws.layout in
    match ws.stack with
    | None -> [], None
    | Some { up; focus; down } ->
      (match List.rev up with
       | [] -> focused_master t ~focus ~down rect
       | master :: _ -> focused_slave t ~focus ~master rect)
  ;;

  let handle_message _wm t (msg : Message.t) =
    match msg with
    | Shrink -> Some { t with split = Float.max 0. (t.split -. t.delta) }
    | Expand -> Some { t with split = Float.min 1. (t.split +. t.delta) }
    | _ -> None
  ;;
end

let two_pane ~delta ~split =
  Layout ((module Layout), { slave = None; delta; split })
;;
