(* Pop-up Menu *)

type time = float

type menu =
{
  mutable hscroll : int;
  mutable vscroll : int;
  items : Ui.menu_entry iarray;
  op : int -> unit;
}

type zoom =
  | Current
  | Track of Data.track
  | Album of Data.album

type custom =
{
  section : int option;
  name : Edit.t;
  expr : Edit.t;
  valid : string -> bool;
  ok : string -> string -> unit;
  cancel : unit -> unit;
}

type t = private
{
  mutable kind : [`Menu of menu | `Zoom of zoom | `Custom of custom] option;
  mutable fullscreen : bool;
  mutable volume_change : time;
}


(* Constructor *)

val make : unit -> t

val clear : t -> unit
val set_menu : t -> Ui.menu_entry iarray -> (int -> unit) -> unit
val set_zoom : t -> zoom -> unit
val set_custom : t -> int option -> string -> string ->
  (string -> bool) -> (string -> string -> unit) -> (unit -> unit) -> unit

val fullscreen : t -> bool -> unit
val volume_change : t -> time -> unit


(* Validation *)

type error = string

val ok : t -> error list


(* Focus *)

val defocus : t -> unit
val foci : t -> Edit.t list


(* Persistence *)

val print_state : t -> Text.t
val print_intern : t -> Text.t
val parse_state : t -> Text.t -> unit
