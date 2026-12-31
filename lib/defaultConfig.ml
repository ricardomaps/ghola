open! ContainersLabels
open! Proto
open Actions
open Actions.Basic

let ( >> ) f g x =
  f x;
  g x
;;

let keys Config.{ modifier; terminal; workspaces; _ } =
  let open River_seat.Modifiers in
  let open Xkbcommon.Keysym in
  let open Int32 in
  let open Layouts in
  let open LayoutOps in
  let digit_keys = [ K_1; K_2; K_3; K_4; K_5; K_6; K_7; K_8; K_9; K_0 ] in
  [ (modifier, K_Down), Wm.windows WindowSet.focus_down
  ; (modifier, K_Up), Wm.windows WindowSet.focus_up
  ; (modifier lor shift, K_Down), Wm.windows WindowSet.swap_down
  ; (modifier lor shift, K_Up), Wm.windows WindowSet.swap_up
  ; (modifier, K_m), Wm.windows WindowSet.focus_master
  ; (modifier lor shift, K_m), Wm.windows WindowSet.swap_master
  ; (modifier lor shift, K_c), kill_focused_window
  ; (modifier, K_Left), send_message Tall.Shrink
  ; (modifier, K_Right), send_message Tall.Expand
  ; (modifier, K_comma), send_message (Tall.IncMasterN 1)
  ; (modifier, K_period), send_message (Tall.IncMasterN (-1))
  ; (modifier, K_n), send_message Choose.NextLayout
  ; (modifier lor shift, K_f), toggle_floating
  ; (modifier, K_f), toggle_fullscreen
  ; (modifier, K_Return), Spawn.spawn terminal
  ; (modifier, K_q), restart
  ; (modifier lor shift, K_q), Wm.exit_wm
  ]
  @ (List.combine_shortest workspaces digit_keys
     |> List.map ~f:(fun (workspace, key) ->
       (mod4, key), Wm.windows (WindowSet.view workspace) >> PointerWarp.warp))
  @ (List.combine_shortest workspaces digit_keys
     |> List.map ~f:(fun (workspace, key) ->
       (mod4 lor ctrl, key), Wm.windows (WindowSet.greedy_view workspace)))
  @ (List.combine_shortest workspaces digit_keys
     |> List.map ~f:(fun (workspace, key) ->
       (mod4 lor shift, key), Wm.windows (WindowSet.shift workspace)))
;;

let pointer_bindings =
  let open River_seat.Modifiers in
  let open WindowSet in
  [ ( (mod4, Button.Btn_left)
    , fun window wm ->
        Wm.windows (focus_window window) wm;
        Mouse.move_window window wm;
        Wm.windows shift_master wm )
  ; ( (mod4, Button.Btn_right)
    , fun window wm ->
        Wm.windows (focus_window window) wm;
        Mouse.resize_window window wm;
        Wm.windows shift_master wm )
  ]
;;

let workspaces = List.range 1 10 |> List.map ~f:Int.to_string

let layout =
  let open Layouts.Tall in
  let open Layouts.Choose in
  let open Layouts.Mirror in
  let open Layouts.Monocle in
  let tiled_layout = tall ~nmaster:1 ~ratio:0.5 ~ratio_increment:0.03 in
  tiled_layout ||| mirror tiled_layout ||| monocle
;;

let startup_hook _ = ()
let manage_hook = fun _ _ -> ()

let config : _ Config.t =
  { keys
  ; pointer_bindings
  ; terminal = "alacritty"
  ; modifier = River_modifier.mod4
  ; layout
  ; workspaces
  ; startup_hook
  ; manage_hook
  ; focus_follows_mouse = false
  ; border_width = 2l
  ; normal_border_color = Color.of_int 0x000000FF
  ; focused_border_color = Color.of_int 0xFF0000FF
  }
;;
