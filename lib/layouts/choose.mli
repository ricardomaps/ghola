type Message.t += FirstLayout | NextLayout | NextNoWrap | JumpToLayout of string

val ( ||| ) : Layout.t -> Layout.t -> Layout.t
