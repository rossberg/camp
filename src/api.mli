(* Graphics/sound API abstraction *)


(* Base types *)

type path = string
type time = float


(* General stuff *)

val is_mac : bool


(* Geometry helpers *)

type point = int * int
type size = int * int
type rect = int * int * int * int

type side = [`Left | `Right]
type face = [`Up | `Down]
type dir = [side | face]
type orientation = [`Horizontal | `Vertical]
type corner = [`NW | `NE | `SW | `SE]
type border = [corner | `N | `S | `W | `E]

val add : point -> point -> point
val sub : point -> point -> point
val mul : point -> point -> point

val inside : point -> rect -> bool


(* Screen *)

type screen = private int

module Screen :
sig
  val num : unit -> int
  val screen : point -> screen
  val pos : screen -> point
  val size : screen -> size
  val rect : screen -> rect
  val min_pos : screen -> point
  val max_size : screen -> size
end


(* Window *)

type window
type buffer
type icon

module Window :
sig
  val init : int -> int -> int -> int -> string -> window

  val closed : window -> bool

  val pos : window -> point
  val size : window -> size
  val rect : window -> rect
  val screen : window -> screen
  val set_pos : window -> int -> int -> unit
  val set_size : window -> int -> int -> unit
  val set_rect : window -> int -> int -> int -> int -> unit
  val set_screen : window -> screen -> unit
  val set_icon : window -> icon -> unit

  val update_screen : window -> screen option

  val min_pos : window -> point
  val max_size : window -> size

  val minimize : window -> unit
  val fullscreen : window -> unit
  val restore : window -> unit
  val is_minimized : window -> bool
  val is_fullscreen : window -> bool

  val hide : window -> unit
  val reveal : window -> unit
  val is_hidden : window -> bool

  val drag : window -> bool
  val resize : window -> size -> size -> float option -> border -> bool

  val scale : window -> int * int
  val rescale : window -> int -> int -> unit

  val fps : window -> int
  val set_fps : window -> int -> unit
end


(* Colors *)

type color =
[
  | `Blank | `Black | `White
  | `Red | `Orange | `Yellow | `Green | `Blue
  | `Gray of int
  | `RGB of int
  | `Trans of color * int
]

module Color :
sig
  val mix : color -> color -> color
  val darken : int -> color -> color
end


(* Fonts *)

type font

module Font :
sig
  val load : window -> path -> int -> int -> int -> bool -> font
end


(* Image *)

type image

module Image :
sig
  type raw = icon
  type prepared = image

  val load : window -> path -> image
  val load_from_memory : window -> string (* mime *) -> string -> image

  val load_raw : path -> raw
  val load_raw_from_memory : string -> string -> raw

  val extract : raw -> int -> int -> int -> int -> raw
  val prepare : window -> raw -> image

  val size : image -> size
end


(* Drawing *)

module Buffer :
sig
  val create : window -> int -> int -> buffer
  val dispose : buffer -> unit
  val size : buffer -> size
  val scale : buffer -> size
  val needed_scale : window -> size
end

module Draw :
sig
  val start : window -> color -> unit
  val finish : window -> screen option  (* some when screen geometry changed *)
  val start_buffered : window -> color -> buffer -> unit
  val finish_buffered : window -> screen option

  val clip : window -> int -> int -> int -> int -> unit
  val unclip : window -> unit

  val buffered : window -> buffer -> unit
  val unbuffered : window -> unit

  val frame : window -> int

  val fill_rect : window -> int -> int -> int -> int -> color -> unit
  val rect : window -> int -> int -> int -> int -> color -> unit
  val fill_circ : window -> int -> int -> int -> int -> color -> unit
  val circ : window -> int -> int -> int -> int -> color -> unit
  val fill_ring : window -> int -> int -> int -> int -> color -> unit
  val spline : window -> float array -> float -> color -> unit
  val fill_tri : window -> int -> int -> int -> int -> int -> int -> color -> unit
  val fill_arrow : window -> int -> int -> int -> int -> color -> dir -> unit
  val gradient : window -> int -> int -> int -> int -> color -> orientation -> color -> unit
  val gradient_circ : window -> int -> int -> int -> int -> color -> color -> unit
  val text : window -> int -> int -> int -> color -> font -> string -> unit
  val rotate_text : window -> float -> float -> int -> float -> color -> font -> string -> unit
  val text_width : window -> int -> font -> string -> int
  val text_spacing : window -> int -> font -> int
  val image : window -> int -> int -> float -> float -> image -> unit
  val image_part : window -> int -> int -> int -> int -> int -> int -> int -> int -> float -> image -> unit
  val buffer : window -> int -> int -> int -> int -> buffer -> unit
end


(* Input devices *)

type modifier = [`Shift | `Command | `Alt]
type key =
[
  | `None
  | `Char of char   (* key wrt English keyboard *)
  | `Local of char  (* key wrt local keyboard mapping *)
  | `Num of char    (* key on num pad *)
  | `Arrow of dir
  | `Page of face
  | `End of face
  | `Return
  | `Enter
  | `Tab
  | `Escape
  | `Backspace
  | `Delete
  | `Insert
  | `F of int
  | `Shift of side
  | `Command of side
  | `Alt of side
  | `Caps
]

type button = [`Left | `Right | `Middle]
type resize = [`N_S | `E_W | `NE_SW | `NW_SE | `All]
type cursor =
[
  | `Default
  | `Arrow
  | `Busy
  | `Blocked
  | `Beam
  | `Crosshair
  | `Point
  | `Resize of resize
]

module Mouse :
sig
  val pos : window -> point
  val delta : window -> point
  val abs_pos : window -> point
  val wheel : window -> float * float
  val is_down : button -> bool
  val is_pressed : button -> bool
  val is_released : button -> bool
  val is_double_click : button -> bool
  val is_triple_click : button -> bool
  val is_drag : button -> bool

  val set_cursor : window -> cursor -> unit
end

module Key :
sig
  val is_down : key -> bool
  val is_pressed : key -> bool
  val is_repeated : key -> bool
  val is_pressed_or_repeated : key -> bool
  val is_released : key -> bool
  val is_modifier_down : modifier -> bool
  val are_modifiers_down : modifier list -> bool

  val char : unit -> Uchar.t

  val name : key -> string
  val modifier_name : modifier -> string
end


(* Audio *)

type audio
type sound

module Audio :
sig
  (* Takes window arg to force it to happen after window init. This is crucial
   * to avoid obscure segfaults when adding processor callbacks! *)
  val init : window -> audio

  val silence : audio -> sound
  val load : audio -> path -> sound  (* returns silence on error *)
  val free : audio -> sound -> unit

  val play : audio -> sound -> unit
  val stop : audio -> unit
  val pause : audio -> unit
  val resume : audio -> unit
  val seek : audio -> time -> unit
  val volume : audio -> float -> unit

  val length : audio -> time
  val played : audio -> time
  val is_playing : audio -> bool

  val channels : audio -> sound -> int
  val depth : audio -> sound -> int
  val rate : audio -> sound -> int
  val bitrate : audio -> sound -> float

  type processor = float array -> unit

  val add_processor : audio -> processor -> unit
  val remove_processor : audio -> processor -> unit
  val remove_all_processors : audio -> unit
end


(* Files *)

module Files :
sig
  val dropped : window -> path list
end


(* Clipboard *)

module Clipboard :
sig
  val read : window -> string option
  val write : window -> string -> unit
end


(* Web *)

module Web :
sig
  val browse : string -> unit
end
