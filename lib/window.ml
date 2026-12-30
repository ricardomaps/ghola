open Proto
open Containers
module Id = Id.Make ()

type t =
  { proxy : [ `V4 ] River_window.t
  ; node : [ `V4 ] River_node.t
  ; id : Id.t
  ; mutable unmanaged : bool
  ; mutable dimensions : Rect.t
  ; mutable title : string option
  ; mutable app_id : string option
  ; mutable identifier : string
  ; mutable parent : Id.t option
  ; mutable min_width : int32
  ; mutable max_width : int32
  ; mutable min_height : int32
  ; mutable max_height : int32
  ; mutable unreliable_pid : int32 option
  ; mutable hidden : bool
  }

let create proxy =
  { proxy
  ; node = River_window.get_node proxy (new River_node.v4)
  ; id = Id.create ()
  ; unmanaged = true
  ; dimensions = Rect.empty
  ; title = None
  ; app_id = None
  ; identifier = ""
  ; parent = None
  ; min_width = 0l
  ; max_width = 0l
  ; min_height = 0l
  ; max_height = 0l
  ; unreliable_pid = None
  ; hidden = false
  }
;;

let destroy window =
  River_window.destroy window.proxy;
  Wayland.Proxy.delete window.proxy
;;

let equal w1 w2 = Id.equal w1.id w2.id

let is_fixed_sized window =
  let open Int32 in
  window.max_height <> 0l
  && window.max_height = window.min_height
  && window.max_width <> 0l
  && window.max_width = window.min_width
;;

let has_parent window = Option.is_some window.parent

(* let set_borders ?(edges = Edges.all) ~width window Color.{ r; g; b; a } = *)
(* River_window.set_borders window.proxy ~edges ~width ~r ~g ~b ~a *)
(* ;; *)
