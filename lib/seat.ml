open Common
open Containers

type t =
  { proxy : [ `V4 ] River_seat.t
  ; layer_shell_proxy : [ `V1 ] River_layer_shell_seat.t
  ; mutable bindings : [ `V2 ] River_xkb_binding.t list
  ; mutable pointer_bindings : [ `V4 ] River_pointer_binding.t list
  ; mutable operation : Operation.t option
  }

let equal : t -> t -> bool = Equal.physical

let create proxy ~keys ~pointer_bindings ~shell_proxy =
  { proxy
  ; bindings = keys
  ; layer_shell_proxy = shell_proxy
  ; operation = None
  ; pointer_bindings
  }
;;

let destroy seat =
  List.iter
    (fun binding ->
       River_xkb_binding.destroy binding;
       Wayland.Proxy.delete binding)
    seat.bindings;
  List.iter
    (fun pointer_binding ->
       River_pointer_binding.destroy pointer_binding;
       Wayland.Proxy.delete pointer_binding)
    seat.pointer_bindings;
  River_seat.destroy seat.proxy;
  Wayland.Proxy.delete seat.proxy
;;
