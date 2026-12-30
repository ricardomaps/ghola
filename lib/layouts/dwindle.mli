type direction =
  | L
  | R
  | U
  | D

type chirality =
  | CW
  | CCW

type Message.t += Expand | Shrink

val dwindle
  :  ?dir:direction
  -> ?chirality:chirality
  -> ?ratio:float
  -> ?delta:float
  -> unit
  -> Layout.t

val spiral
  :  ?dir:direction
  -> ?chirality:chirality
  -> ?ratio:float
  -> ?delta:float
  -> unit
  -> Layout.t

val squeeze : ?dir:direction -> ?ratio:float -> ?delta:float -> unit -> Layout.t
