open Layout

module Layout = struct
  type t = Full [@@deriving yojson]

  let description _ = "Full"
  let handle_message _ _ _ = None

  let run_layout _ (workspace : _ Window_set.workspace) rect =
    match workspace.stack with
    | None -> [], None
    | Some stack -> [ rect, stack.focus ], None
  ;;
end

let full = Layout ((module Layout), Full)
