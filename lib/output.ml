open Proto
open Containers
module Id = Id.Make ()

type t =
  { proxy : [ `V4 ] River_output.t
  ; layer_shell_proxy : [ `V1 ] River_layer_shell_output.t
  ; id : Id.t
  ; mutable uninitialized : bool
  ; mutable wl_output : int32
  ; mutable geometry : Rect.t
  ; mutable working_geometry : Rect.t
  }

let create proxy layer_shell_proxy =
  { proxy
  ; layer_shell_proxy
  ; id = Id.create ()
  ; uninitialized = true
  ; geometry = Rect.empty
  ; working_geometry = Rect.empty
  ; wl_output = 0l
  }
;;

let destroy output =
  River_output.destroy output.proxy;
  Wayland.Proxy.delete output.proxy;
  River_layer_shell_output.destroy output.layer_shell_proxy;
  Wayland.Proxy.delete output.layer_shell_proxy
;;

let equal o1 o2 = Id.equal o1.id o2.id
