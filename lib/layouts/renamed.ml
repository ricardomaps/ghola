open Ppx_yojson_conv_lib.Yojson_conv.Primitives
open Containers
open Layout

type rename =
  | Replace of string
  | Prepend of string
  | Append of string
  | Prepend_words of string
  | Append_words of string
  | Cut_left of int
  | Cut_right of int
  | Cut_words_left of int
  | Cut_words_right of int
  | Chain of rename list
[@@deriving yojson]

let words = String.split_all ~sep:" " ~drop:String.is_empty

let rec apply r d =
  match r with
  | Replace s -> s
  | Prepend s -> s ^ " " ^ d
  | Append s -> d ^ " " ^ s
  | Prepend_words ws -> String.concat " " (words d @ [ ws ])
  | Append_words ws -> String.concat " " (ws :: words d)
  | Cut_left n -> String.drop n d
  | Cut_right n -> String.take (String.length d - n) d
  | Cut_words_left n -> words d |> List.drop n |> String.concat " "
  | Cut_words_right n ->
    let ws = words d in
    List.take (List.length ws - n) ws |> String.concat " "
  | Chain rs -> List.fold_left (fun d r -> apply r d) d rs
;;

module Layout (L : Layout.S) = struct
  type t = rename * L.t
  [@@deriving yojson]

  let description (r, l) = L.description l |> apply r

  let handle_message wm (r, l) msg =
    L.handle_message wm l msg |> Option.map (fun l -> (r, l))
  ;;

  let run_layout wm Window_set.({ layout = (r, l); _ } as workspace) rect =
    let tiles, state = L.run_layout wm { workspace with layout = l } rect in
    tiles, Option.map (fun l -> (r, l)) state
  ;;
end

let renamed rename (Layout ((module L), l)) =
  let module M = Layout (L) in
  Layout ((module M), (rename, l))
;;

let named s = renamed (Replace s)
