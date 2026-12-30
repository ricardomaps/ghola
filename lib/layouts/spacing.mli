type border =
  { top : int32
  ; bottom : int32
  ; right : int32
  ; left : int32
  }

type Message.t +=
  | Set_screen_spacing of border
  | Set_window_spacing of border
  | Modify_screen_spacing of (border -> border)
  | Modify_window_spacing of (border -> border)
  | Toggle_screen_spacing
  | Toggle_window_spacing

val uniform : int32 -> border

val spacing_raw
  :  smart:bool
  -> screen_border:border
  -> screen_enabled:bool
  -> window_border:border
  -> window_enabled:bool
  -> Layout.t
  -> Layout.t

val spacing : int32 -> Layout.t -> Layout.t
val smart_spacing : int32 -> Layout.t -> Layout.t
