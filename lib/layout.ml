module type S = sig
  type t

  val description : t -> string

  val run_layout
    :  'l Wm.t
    -> t WindowSet.workspace
    -> Rect.t
    -> (Window.Id.t * Rect.t) list * t option

  val handle_message : 'l Wm.t -> t -> Message.t -> t option
  val yojson_of_t : t -> Yojson.Safe.t
  val t_of_yojson : Yojson.Safe.t -> t
end

type t = Layout : (module S with type t = 'a) * 'a -> t
