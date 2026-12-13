open! Containers
open Layout

module Make (A : Layout.S) (B : Layout.S) = struct
  open Ppx_yojson_conv_lib.Yojson_conv.Primitives
  type t =
    { ids : string list
    ; choice : bool
    ; a : A.t
    ; b : B.t
    }
  [@@deriving yojson]

  let description t =
    if t.choice then A.description t.a
    else B.description t.b
  ;;

  let handle_message wm t msg =
    if t.choice then
      A.handle_message wm t.a msg |> Option.map (fun a -> { t with a })
    else
      B.handle_message wm t.b msg |> Option.map (fun b -> { t with b })

  (* using mutable fields would make it so returning Some here is not needed *)
  (* should that be done? *)
  let run_layout wm (Window_set.({ layout = t; _ } as workspace)) rect =
    if List.mem ~eq:String.equal workspace.tag t.ids
    then (
      let tiles, state = A.run_layout wm { workspace with layout = t.a } rect in
      let a = Option.value ~default:t.a state in
      tiles, Some { t with a; choice = true })
    else (
      let tiles, state = B.run_layout wm { workspace with layout = t.b } rect in
      let b = Option.value ~default:t.b state in
      tiles, Some { t with b; choice = false })
  ;;
end

let mod_workspaces ids f (Layout ((module L), l) as layout) =
  let Layout ((module G), g) = f layout in
  Layout ((module Make (G) (L)), { ids; choice = false; a = g; b = l })

let mod_workspace id = mod_workspaces [id]

let on_workspaces ids a = mod_workspaces ids (Fun.const a)

let on_workspace id = on_workspaces [ id ]
