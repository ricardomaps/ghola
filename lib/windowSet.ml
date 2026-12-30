open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open ContainersLabels
module M = Window.Id.Map
module S = Window.Id.Set

type 'layout workspace =
  { tag : string
  ; layout : 'layout
  ; stack : Window.Id.t Zipper.t option
  }
[@@deriving yojson]

type 'layout screen =
  { workspace : 'layout workspace
  ; output : Output.Id.t
  }
[@@deriving yojson]

type 'layout t =
  { visible : 'layout screen list
  ; hidden : 'layout workspace list
  ; floating : FloatRect.t M.t
  ; fullscreen : S.t
  }
[@@deriving yojson]

let find_pop ~f l =
  let rec go acc = function
    | [] -> None
    | x :: xs when f x -> Some (x, List.rev acc @ xs)
    | x :: xs -> go (x :: acc) xs
  in
  go [] l
;;

let create layout tags =
  if List.is_empty tags
  then invalid_arg "Window_set.create called with empty tag list"
  else (
    let workspaces = List.map ~f:(fun tag -> { tag; layout; stack = None }) tags in
    { visible = []; hidden = workspaces; floating = M.empty; fullscreen = S.empty })
;;

let workspaces window_set =
  let seen = List.map ~f:(fun screen -> screen.workspace) window_set.visible in
  seen @ window_set.hidden
;;

let all_windows window_set =
  workspaces window_set
  |> List.concat_map ~f:(fun workspace ->
    Option.map_or ~default:[] Zipper.to_list workspace.stack)
;;

let window_mem window_id window_set =
  all_windows window_set |> List.mem ~eq:Window.Id.equal window_id
;;

let output_mem name window_set =
  window_set.visible
  |> List.map ~f:(fun screen -> screen.output)
  |> List.mem ~eq:Output.Id.equal name
;;

(* TODO: think about what to do when there are more screens than workspaces *)
let add_screen output window_set =
  let screen = { output; workspace = List.hd window_set.hidden } in
  { window_set with
    visible = screen :: window_set.visible
  ; hidden = List.tl window_set.hidden
  }
;;

let remove_screen output window_set =
  match find_pop window_set.visible ~f:(fun s -> Output.Id.equal s.output output) with
  | None -> window_set
  | Some (screen, visible) ->
    { window_set with visible; hidden = screen.workspace :: window_set.hidden }
;;

let current_workspace { visible; hidden } =
  match visible with
  | [] -> List.hd hidden
  | current :: _ -> current.workspace
;;

let map_current_workspace f window_set =
  match window_set.visible with
  | current :: rest ->
    { window_set with visible = { current with workspace = f current.workspace } :: rest }
  | [] ->
    let current, rest = List.hd_tl window_set.hidden in
    { window_set with hidden = f current :: rest }
;;

let update_stack f ~default =
  map_current_workspace (fun current ->
    { current with stack = Option.map_or ~default f current.stack })
;;

let map_stack f = update_stack ~default:None (fun stack -> Some (f stack))

let focused_window window_set =
  let current = current_workspace window_set in
  Option.map (fun (stack : _ Zipper.t) -> stack.focus) current.stack
;;

let current_tag window_set =
  let current = current_workspace window_set in
  current.tag
;;

let focus_up window_set = map_stack Zipper.focus_up window_set
let focus_down window_set = map_stack Zipper.focus_down window_set
let swap_up window_set = map_stack Zipper.swap_up window_set
let swap_down window_set = map_stack Zipper.swap_down window_set
let focus_master window_set = map_stack Zipper.focus_master window_set
let focus_last window_set = map_stack Zipper.focus_last window_set
let swap_master window_set = map_stack Zipper.swap_master window_set
let shift_master window_set = map_stack Zipper.shift_master window_set

let insert_up window =
  update_stack
    ~default:(Some (Zipper.singleton window))
    (fun stack -> Some (Zipper.insert_up window stack))
;;

let insert_down window =
  update_stack
    ~default:(Some (Zipper.singleton window))
    (fun stack -> Some (Zipper.insert_down window stack))
;;

let lookup_workspace output window_set =
  window_set.visible
  |> List.find_opt ~f:(fun screen -> Output.Id.equal screen.output output)
  |> Option.map (fun screen -> screen.workspace.tag)
;;

let tag_mem tag window_set =
  workspaces window_set
  |> List.map ~f:(fun workspace -> workspace.tag)
  |> List.mem ~eq:String.equal tag
;;

let map_workspaces f window_set =
  let f_screen screen = { screen with workspace = f screen.workspace } in
  { window_set with
    visible = List.map ~f:f_screen window_set.visible
  ; hidden = List.map ~f window_set.hidden
  }
;;

let map_layouts f window_set =
  let f_workspace w = { w with layout = f w.layout } in
  let f_screen s = { s with workspace = f_workspace s.workspace } in
  { window_set with
    visible = List.map ~f:f_screen window_set.visible
  ; hidden = List.map ~f:f_workspace window_set.hidden
  }
;;

let rename_tag old_tag new_tag window_set =
  map_workspaces (fun w ->
    if String.equal w.tag old_tag then { w with tag = new_tag } else w)
;;

let find_tag window window_set =
  workspaces window_set
  |> List.find_opt ~f:(fun workspace ->
    let windows = Option.map_or ~default:[] Zipper.to_list workspace.stack in
    List.memq window ~set:windows)
  |> Option.map (fun workspace -> workspace.tag)
;;

let view_hidden tag window_set =
  match find_pop window_set.hidden ~f:(fun w -> String.(w.tag = tag)) with
  | None -> window_set
  | Some (workspace, rest) ->
    (match window_set.visible with
     | [] -> { window_set with hidden = workspace :: rest }
     | current :: visible ->
       { window_set with
         visible = { current with workspace } :: visible
       ; hidden = current.workspace :: rest
       })
;;

let view tag window_set =
  match find_pop window_set.visible ~f:(fun scr -> String.(scr.workspace.tag = tag)) with
  | Some (screen, rest) -> { window_set with visible = screen :: rest }
  | None -> view_hidden tag window_set
;;

let greedy_view tag window_set =
  if String.equal (current_tag window_set) tag
  then window_set
  else (
    match
      find_pop window_set.visible ~f:(fun scr -> String.(scr.workspace.tag = tag))
    with
    | None -> view_hidden tag window_set
    | Some (_, []) -> window_set
    | Some (target, current :: rest) ->
      let current_workspace = current.workspace in
      let current = { current with workspace = target.workspace } in
      let target = { target with workspace = current_workspace } in
      { window_set with visible = current :: target :: rest })
;;

let focus_window window window_set =
  let focused ss = Option.equal Window.Id.equal (Some window) (focused_window ss) in
  let rec go ss = if focused ss then ss else go (focus_up ss) in
  if focused window_set
  then window_set
  else
    find_tag window window_set
    |> Option.map_or ~default:window_set (fun tag -> go (view tag window_set))
;;

let remove_window window_id window_set =
  let delete_from_workspace ws =
    let f = Zipper.filter (fun w -> not @@ Window.Id.equal w window_id) in
    { ws with stack = Option.bind ws.stack f }
  in
  let delete_from_screen s = { s with workspace = delete_from_workspace s.workspace } in
  { visible = List.map ~f:delete_from_screen window_set.visible
  ; hidden = List.map ~f:delete_from_workspace window_set.hidden
  ; floating = M.remove window_id window_set.floating
  ; fullscreen = S.remove window_id window_set.fullscreen
  }
;;

let float window rel window_set =
  { window_set with floating = M.add window rel window_set.floating }
;;

let tile window window_set =
  { window_set with floating = M.remove window window_set.floating }
;;

let fullscreen window window_set =
  { window_set with fullscreen = S.add window window_set.fullscreen }
;;

let unfullscreen window window_set =
  { window_set with fullscreen = S.remove window window_set.fullscreen }
;;

let is_floating window_set window = M.mem window window_set.floating
let is_tiled window_set window = not (is_floating window_set window)
let is_fullscreen window_set window = S.mem window window_set.fullscreen

let is_screen_focus window_id window_set =
  let is_focus Zipper.{ focus; _ } = Window.Id.equal window_id focus in
  List.exists window_set.visible ~f:(fun screen ->
    Option.for_all is_focus screen.workspace.stack)
;;

let on_workspace tag f window_set =
  map_workspaces (fun w -> if String.equal w.tag tag then f w else w) window_set
;;

let shift_window tag window window_set =
  match find_tag window window_set with
  | Some from when String.( <> ) from tag && tag_mem tag window_set ->
    window_set
    |> on_workspace from (fun workspace ->
      let open Option in
      { workspace with
        stack =
          workspace.stack >>= Zipper.filter (fun w -> not @@ Window.Id.equal w window)
      })
    |> on_workspace tag (fun workspace ->
      { workspace with
        stack =
          Option.map_or
            ~default:(Some (Zipper.singleton window))
            (fun w -> Some (Zipper.insert_up window w))
            workspace.stack
      })
  | _ -> window_set
;;

let shift tag window_set =
  match focused_window window_set with
  | None -> window_set
  | Some window -> shift_window tag window window_set
;;
