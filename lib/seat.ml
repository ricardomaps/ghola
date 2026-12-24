open Proto
open Containers

module Id = struct
  type t = int

  let next = ref (-1)

  let create () =
    incr next;
    !next
  ;;

  let equal = Int.equal
  let compare = Int.compare
end

type t =
  { proxy : [ `V4 ] River_seat.t
  ; layer_shell_proxy : [ `V1 ] River_layer_shell_seat.t
  ; id : Id.t
  ; mutable wl_seat : int32
  ; mutable bindings : [ `V2 ] River_xkb_binding.t list
  ; mutable pointer_bindings : [ `V4 ] River_pointer_binding.t list
  ; mutable operation : Operation.t option
  }

let equal s1 s2 = Id.equal s1.id s2.id

let create proxy ~keys ~pointer_bindings ~shell_proxy =
  { proxy
  ; id = Id.create ()
  ; wl_seat = 0l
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

let focus window seat = River_seat.focus_window seat.proxy ~window
