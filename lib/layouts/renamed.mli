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

val renamed : rename -> Layout.t -> Layout.t
val named : string -> Layout.t -> Layout.t
