(* Run Popup UI *)

(* Runners *)

val run : State.t -> unit

(* Initiate Menus *)

val zoom : State.t -> Popup.zoom -> unit
val fullscreen : State.t -> unit

val command_menu : State.t -> (Ui.menu_entry * (unit -> unit)) iarray -> unit
val header_menu :
  State.t ->
  Library.section option ->
  ('c, 'd) Table.t ->
  ('c, [< Data.any_attr_ex > `Custom] as 'a) Library.view ->
  ('x, 'b) Data.kind ->
  int -> 'a list -> 'a list ->
  (unit -> unit) option ->
  unit
