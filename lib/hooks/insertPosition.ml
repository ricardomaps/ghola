type position =
  | Master
  | End
  | Above
  | Below

type focus =
  | Newer
  | Older

let viewing window f ws =
  let current = WindowSet.current_tag ws in
  let tag = WindowSet.find_tag window ws in
  match tag with
  | None -> ws
  | Some tag -> WindowSet.(view tag ws |> f |> view current)
;;

let insert_position ~position ~focus window wm =
  let insert ws =
    let ws' =
      match position with
      | Master -> WindowSet.(focus_master ws |> insert_up window)
      | End -> WindowSet.(focus_last ws |> insert_down window)
      | Above -> WindowSet.insert_up window ws
      | Below -> WindowSet.insert_down window ws
    in
    match WindowSet.focused_window ws, focus with
    | Some w, Older -> WindowSet.focus_window w ws'
    | _ -> ws'
  in
  let f = viewing window (fun ws -> WindowSet.remove_window window ws |> insert) in
  Wm.windows f wm
;;
