open Layout

module L = struct
  type t = Monocle [@@deriving yojson]

  let description _ = "Monocle"
  let handle_message _ _ _ = None

  let run_layout _ (workspace : _ WindowSet.workspace) rect =
    match workspace.stack with
    | None -> [], None
    | Some stack -> [ stack.focus, rect ], None
  ;;
end

let monocle = Layout ((module L), Monocle)
