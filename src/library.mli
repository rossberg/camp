(* Library *)

open Data

type display = [`Table | `Grid]

type 'attr view =
{
  mutable shown : display option;
  mutable columns : 'attr columns;
  mutable sorting : 'attr sorting;
}

type artists_view = artist_attr_ex view
type albums_view = album_attr_ex view
type tracks_view = track_attr_ex view

type views =
{
  mutable custom : time;  (* most recent change; 0.0 = non-custom *)
  mutable divider_width : int;
  mutable divider_height : int;
  artists : artists_view;
  albums : albums_view;
  tracks : tracks_view;
}

type observer =
{
  mutable folded : bool;
  mutable views : views;  (* shared between all observers *)
  artists : (artist, Cache.t) Table.t option ref;
  albums : (album, Cache.t) Table.t option ref;
  tracks : (track, Cache.t) Table.t option ref;
}

type dir = observer array Data.dir
type scan
type cover

type section = private
{
  library : t;
  mutable index : int;
  mutable current : dir option;
  mutable error : string;
  mutable error_time : time;
  mutable refresh_time : time;
  mutable query : Query.query option;
  search : Edit.t;
  browser : (dir, Cache.t) Table.t;
  mutable artists : (artist, Cache.t) Table.t;
  mutable albums : (album, Cache.t) Table.t;
  mutable tracks : (track, Cache.t) Table.t;
}

and t = private
{
  mutable root : dir;
  mutable sections : section array;
  mutable log : Log.t option;
  mutable renaming : (section * int) option;
  rename : Edit.t;
  covers : cover Map.Make(String).t Atomic.t;
  mutable covers_shown : bool;
  mutable age_covers : (path * cover) Seq.t;
  mutable views_clip : views option;
  mutable views_dir_default : views;
  mutable views_album_default : views;
  mutable views_playlist_default : views;
  scan : scan;
}


(* Constructor *)

val max_sections : int

val make : unit -> t
val make_views : unit -> views
val make_views_none : unit -> views
val clone_views : views -> views
val update_views : views -> views -> unit
val make_observers : bool -> views -> observer array


(* Validation *)

type error = string

val ok : t -> error list


(* Error Message *)

val error : t -> section option -> string -> unit


(* Persistence *)

val print_state : t -> Text.t
val print_intern : t -> Text.t
val parse_state : t -> Text.t -> unit  (* assumes roots already set *)

val save_db : t -> unit
val load_db : t -> unit

val save_browsers : t -> unit
val load_browsers : t -> unit

val save_playlist : section -> unit


(* Scanning *)

type scan_mode = [`Quick | `Thorough]

val rescan_root : t -> scan_mode -> unit
val rescan_dirs : t -> scan_mode -> dir array -> unit
val rescan_tracks : t -> scan_mode -> track array -> unit

val rescan_busy : t -> string option

val refresh_after_rescan : t -> unit


(* Library *)

val insert_roots : t -> section option -> path list -> int -> bool
val remove_roots : t -> section option -> path list -> bool

val find_dir : t -> path -> dir option
val find_parent : t -> dir -> dir option
val find_parents : t -> dir -> dir list
val find_parent_pos : t -> dir -> int
val has_track : t -> track -> bool


(* Browser *)

val length_browser : section -> int

val focus_search : section -> unit
val focus_browser : section -> unit
val refresh_browser : section -> unit

val selected_dir : section -> int option
val select_dir : section -> int -> unit
val deselect_dir : section -> unit

val insert_dir : section -> path -> dir option
val remove_dir : section -> path -> bool
val reverse_dir : section -> dir -> unit
val move_dir : section -> dir -> int -> int -> unit
val save_dir : section -> dir -> unit
val fold_dir : section -> dir -> bool -> unit
val find_entry_dir : section -> dir -> int option

val current_is_all : section -> bool
val current_is_root : section -> bool
val current_is_dir : section -> bool
val current_is_album : section -> bool
val current_is_playlist : section -> bool
val current_is_viewlist : section -> bool
val current_is_shown_playlist : section -> bool  (* tracks view is active *)
val current_is_shown_viewlist : section -> bool  (* tracks view is active *)
val current_is_plain_playlist : section -> bool  (* tracks view is sorted by pos *)


(* Modals *)

val start_rename : t -> section -> int -> unit
val end_rename : t -> bool -> unit
val start_log : t -> Log.t -> unit
val end_log : t -> unit


(* Sections *)

val rotate_sections : t -> int -> int -> int -> unit

val refresh_all : t -> unit


(* Views *)

val attr_name : [< any_attr_ex] -> string
val attr_align : [< any_attr_ex] -> [`Left | `Right | `Center]

val refresh_tracks_sync : section -> unit
val refresh_albums_tracks_sync : section -> unit
val refresh_artists_albums_tracks_sync : section -> unit

val refresh_tracks :
  ?busy: bool -> ?after: (unit -> unit) -> section -> unit
val refresh_albums_tracks :
  ?busy: bool -> ?after: (unit -> unit) -> section -> unit
val refresh_artists_albums_tracks :
  ?busy: bool -> ?after: (unit -> unit) -> section -> unit

val refresh_artists_is_busy : section -> bool
val refresh_albums_is_busy : section -> bool
val refresh_tracks_is_busy : section -> bool

val reorder_artists : section -> unit
val reorder_albums : section -> unit
val reorder_tracks : section -> unit

val focus_artists : section -> unit
val focus_albums : section -> unit
val focus_tracks : section -> unit

val defocus_section : section -> unit
val defocus : t -> unit

val has_selection : section -> bool
val num_selected : section -> int
val first_selected : section -> int option
val last_selected : section -> int option
val is_selected : section -> int -> bool
val selected : section -> track array

val select : section -> int -> int -> unit
val deselect : section -> int -> int -> unit
val select_all : section -> unit
val deselect_all : section -> unit
val select_invert : section -> unit

val set_search : section -> string -> unit
val clear_search : section -> unit
val refresh_search : section -> unit

val touch_views : views -> unit
val copy_views : section -> unit
val paste_views : section -> unit
val default_views : section -> unit
val template_views : section -> unit
val inherit_views : section -> bool -> unit
val propagate_views : section -> bool -> unit

val make_viewlist : section -> dir -> string

val dirty_all : t -> unit


(* Playlist Editing *)

val length : section -> int
val tracks : section -> track array
val table : section -> (track, Cache.t) Table.t

val insert : section -> int -> track array -> unit
val append : section -> track array -> unit
val replace_all : section -> track array -> unit
val replace_map : section -> track Map.Make(String).t -> bool -> unit

val remove_all : section -> unit
val remove_selected : section -> unit
val remove_unselected : section -> unit
val remove_invalid : section -> bool -> unit
val remove_duplicates : section -> bool -> unit

val move_selected : section -> int -> unit
val reverse_selected : section -> unit
val reverse_all : section -> unit
val reorder_all : section -> unit

val undo : section -> unit
val redo : section -> unit


(* Playlist Repair *)

type repair_map = track list Map.Make(String).t

val repair_key : path -> string
val repair_map : t -> (dir -> unit) -> repair_map
val repair_path : repair_map -> path -> path ->
  [`Ok | `Replace of track | `Ambiguous of track list | `Missing]


(* Covers *)

val load_cover : t -> Api.window -> path -> Api.image option
val purge_covers : t -> unit
val activate_covers : t -> bool -> unit
