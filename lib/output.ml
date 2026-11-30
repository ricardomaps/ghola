open Common
open Containers

type t =
  { proxy : [ `V4 ] River_output.t
  ; layer_shell_proxy : [ `V1 ] River_layer_shell_output.t
  ; mutable name : int32
  ; mutable geometry : Rect.t
  ; mutable working_geometry : Rect.t
  }

let create proxy layer_shell_proxy =
  { proxy
  ; layer_shell_proxy
  ; geometry = Rect.empty
  ; working_geometry = Rect.empty
  ; name = 0l
  }
;;

let destroy output =
  River_output.destroy output.proxy;
  Wayland.Proxy.delete output.proxy;
  River_layer_shell_output.destroy output.layer_shell_proxy;
  Wayland.Proxy.delete output.layer_shell_proxy
;;

let equal : t -> t -> bool = Equal.physical
