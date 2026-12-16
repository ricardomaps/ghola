open Layout

module Layout = struct
  type t = Monocle [@@deriving yojson]

  let description _ = "Monocle"
  let handle_message _ _ _ = None

  let run_layout _ (workspace : _ Window_set.workspace) rect =
    match workspace.stack with
    | None -> [], None
    | Some stack -> [ rect, stack.focus ], None
  ;;
end

let monocle = Layout ((module Layout), Monocle)
