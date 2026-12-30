val mod_workspaces : string list -> (Layout.t -> Layout.t) -> Layout.t -> Layout.t
val mod_workspace : string -> (Layout.t -> Layout.t) -> Layout.t -> Layout.t
val on_workspaces : string list -> Layout.t -> Layout.t -> Layout.t
val on_workspace : string -> Layout.t -> Layout.t -> Layout.t
