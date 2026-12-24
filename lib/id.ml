module Make () = struct
  module T = struct
    open Ppx_yojson_conv_lib.Yojson_conv.Primitives

    type t = int [@@deriving yojson]

    let next = ref (-1)

    let create () =
      incr next;
      !next
    ;;

    let equal = Int.equal
    let compare = Int.compare
  end

  include T

  module Map = struct
    module M = Map.Make (T)
    include M

    let yojson_of_t yojson_of_a m =
      `List
        (M.bindings m |> List.map (fun (k, v) -> `List [ T.yojson_of_t k; yojson_of_a v ]))
    ;;

    let t_of_yojson a_of_yojson = function
      | `List kvs ->
        List.map
          (function
            | `List [ k; v ] -> T.t_of_yojson k, a_of_yojson v
            | _ -> failwith "Window_set.M.t_of_yojson: expected a [key, value] pair")
          kvs
        |> M.of_list
      | _ -> failwith "Window_set.M.t_of_yojson: expected a list"
    ;;
  end

  module Set = struct
    module S = Set.Make (T)
    include S

    let yojson_of_t s = `List (S.elements s |> List.map T.yojson_of_t)

    let t_of_yojson = function
      | `List vs -> List.map T.t_of_yojson vs |> S.of_list
      | _ -> failwith "Id.Set.t_of_yojson: expected a list"
    ;;
  end
end
