module Make () : sig
  type t [@@deriving yojson]

  val create : unit -> t
  val equal : t -> t -> bool
  val compare : t -> t -> int

  module Map : sig
    include Map.S with type key = t

    val yojson_of_t : ('a -> Yojson.Safe.t) -> 'a t -> Yojson.Safe.t
    val t_of_yojson : (Yojson.Safe.t -> 'a) -> Yojson.Safe.t -> 'a t
  end

  module Set : sig
    include Set.S with type elt = t

    val yojson_of_t : t -> Yojson.Safe.t
    val t_of_yojson : Yojson.Safe.t -> t
  end
end
