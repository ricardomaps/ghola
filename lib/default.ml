open! Containers
open! Common
open Wm
open Manage

let keys Config.{ modifier; terminal; workspaces; _ } =
  let open River_seat.Modifiers in
  let open Xkbcommon.Keysym in
  let open Int32 in
  let open Layouts in
  let digit_keys = [ K_1; K_2; K_3; K_4; K_5; K_6; K_7; K_8; K_9; K_0 ] in
  Hashtbl.of_list
  @@ [ (modifier, K_Down), windows Window_set.focus_down
     ; (modifier, K_Up), windows Window_set.focus_up
     ; (modifier lor shift, K_Down), windows Window_set.swap_down
     ; (modifier lor shift, K_Up), windows Window_set.swap_up
     ; (modifier lor shift, K_c), kill_focused_window
     ; (modifier, K_m), windows Window_set.focus_master
     ; (modifier lor shift, K_m), windows Window_set.swap_master
     ; (modifier, K_Left), send_message Tall.Shrink
     ; (modifier, K_Right), send_message Tall.Expand
     ; (modifier, K_comma), send_message (Tall.IncMasterN 1)
     ; (modifier, K_period), send_message (Tall.IncMasterN (-1))
     ; (modifier, K_n), send_message Choose.NextLayout
     ; (modifier, K_t), tile_window
     ; (modifier lor shift, K_f), float_window
     ; (modifier, K_f), fullscreen_window
     ; (modifier, K_Return), spawn terminal
     ; (modifier lor shift, K_q), exit_wm
     ]
  @ (List.combine_shortest workspaces digit_keys
     |> List.map (fun (workspace, key) ->
       (mod4, key), windows (Window_set.view workspace)))
  @ (List.combine_shortest workspaces digit_keys
     |> List.map (fun (workspace, key) ->
       (mod4 lor shift, key), windows (Window_set.shift workspace)))
;;

let pointer_bindings =
  let open River_seat.Modifiers in
  let open Window_set in
  [ ( (mod4, Button.Btn_left)
    , fun window wm ->
        windows (focus_window window) wm;
        move_window window wm;
        windows shift_master wm )
  ; ( (mod4, Button.Btn_right)
    , fun window wm ->
        windows (focus_window window) wm;
        resize_window window wm;
        windows shift_master wm )
  ]
;;

let workspaces = List.range 1 9 |> List.map Int.to_string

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
  ; border_width = 2
  ; normal_border_color = Color.of_int 0x000000FF
  ; focused_border_color = Color.of_int 0xFF0000FF
  }
;;
