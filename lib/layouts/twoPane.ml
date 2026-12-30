open Layout

type Message.t += Shrink = Tall.Shrink | Expand = Tall.Expand

module Layout = struct
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives

  type t =
    { pupil : Window.Id.t option
    ; ratio : float
    ; ratio_increment : float
    }
  [@@deriving yojson]

  let description _ = "Two Pane"

  let focused_master t ~focus ~down rect =
    let left, right = Rect.split_horizontally_by t.ratio rect in
    match down with
    | [] -> [ focus, rect ], Some { t with pupil = None }
    | next :: _ ->
      (match t.pupil with
       | Some win when List.mem win down && focus <> win ->
         [ focus, left; win, right ], None
       | Some _ | None -> [ focus, left; next, right ], Some { t with pupil = Some next })
  ;;

  let focused_slave t ~focus ~master rect =
    let left, right = Rect.split_horizontally_by t.ratio rect in
    [ master, left; focus, right ], Some { t with pupil = Some focus }
  ;;

  let run_layout _wm (ws : t WindowSet.workspace) rect =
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
    | Shrink -> Some { t with ratio = Float.max 0. (t.ratio -. t.ratio_increment) }
    | Expand -> Some { t with ratio = Float.min 1. (t.ratio_increment +. t.ratio) }
    | Restart.Restore (nw, _) -> Some { t with pupil = Option.bind t.pupil nw }
    | _ -> None
  ;;
end

let two_pane ~ratio ~ratio_increment =
  Layout ((module Layout), { pupil = None; ratio; ratio_increment })
;;
