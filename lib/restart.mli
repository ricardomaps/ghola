type Message.t +=
  | Restore of (Window.Id.t -> Window.Id.t option) * (Output.Id.t -> Output.Id.t option)

val save_state : Layout.t Wm.t -> unit
val load_state : Layout.t Wm.t -> unit
