(* Unicode Helpers *)

val is_ascii : string -> bool
val is_utf8 : string -> bool
val has_utf16_bom : string -> bool

val utf8_length : string -> int
val utf8_code_length_from : string -> int -> int

val transcode_utf16 : string -> string
val asciify : string -> string

val lowercase_utf_8 : string -> string
val uppercase_utf_8 : string -> string
val casefold_utf_8 : string -> string

val sort_key_utf_8 : string -> string
val compare_utf_8 : string -> string -> int

val search_key_utf_8 : string -> string
val includes_utf_8 : affix: string -> string -> bool
val includes_utf_8_caseless :affix: string -> string -> bool
val includes_utf_8_diacriticless : affix: string -> string -> bool
