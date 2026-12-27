(* Generic Handling of Editable Track View UI *)

open Audio_file

module Set = Set.Make(String)
module Map = Map.Make(String)

type path = File.path
type dir = Library.dir
type state = State.t
type section = Library.section
type table = (Data.track, Ui.cached) Table.t


(* Helpers *)

let exec prog args =
  let cmd = Filename.quote_command prog args in
  let cmd' = if not Sys.win32 then cmd else
    "\"start /b ^\"^\" " ^ String.drop_first 1 cmd in
  ignore (Sys.command cmd')

let fmt = Printf.sprintf


(* Spinner *)

let spin_delay = 3
let spins = [|"|"; "/"; "-"; "\\"|]

let spin (st : state) =
  let win = Ui.window st.geometry.ui in
  spins.(Api.Draw.frame win / spin_delay mod Array.length spins)

let spin_changed (st : state) =
  let win = Ui.window st.geometry.ui in
  Api.Draw.frame win mod spin_delay = 0



(* Sections *)

let array_swap a i j =
  let temp = a.(i) in
  a.(i) <- a.(j);
  a.(j) <- temp

let array_rotate a i n d =
  assert (abs d = 1);
  for j = 0 to n - 2 do
    let k1 = i + (n - d*j) mod n in
    let k2 = i + (n - d*(j + 1)) mod n in
    array_swap a k1 k2;
  done

let rotate_sections (st : state) i d =
  let geo = st.geometry in
  let n = geo.library_split + 1 - i in
  Library.rotate_sections st.library i n d;
  array_rotate geo.section_heights i n d;
  array_rotate geo.left_widths i n d;
  array_rotate geo.upper_heights i n d;
  array_rotate geo.right_shown i n d;
  array_rotate geo.lower_shown i n d;
  Option.iter (fun j ->
    if j >= i then geo.log_shown <- Some (i + (n + j - i + d) mod n)
  ) geo.log_shown

let library_split_at (st : state) i =
  (* Insert new section at pos i, taking space from section max 0 (i - 1) *)
  let geo = st.geometry in
  let n = geo.library_split in
  assert (n < Library.max_sections);
  assert (i <= n);
  State.delay st (fun () ->
    let i' = max 0 (i - 1) in
    let h = geo.section_heights.(i') in
    rotate_sections st i (+1);
    Data.iter_dir (fun (dir : dir) ->
      dir.observer.(i' + 1).folded <- dir.observer.(i').folded
    ) st.library.root;
    Library.refresh_browser st.library.sections.(i' + 1);
    geo.section_heights.(i') <- h - h/2;
    geo.section_heights.(i' + 1) <- h/2;
    Geometry.change_split geo (n + 1) (Some (i', +1));
  )

let library_join_at (st : state) i =
  let geo = st.geometry in
  let n = geo.library_split in
  assert (n > 1);
  assert (i < n);
  State.delay st (fun () ->
    Library.deselect_dir st.library.sections.(i);
    Library.defocus_section st.library.sections.(i);
    let i' = max 0 (i - 1) in
    let h1 = geo.section_heights.(i') in
    let h2 = geo.section_heights.(i' + 1) in
    geo.section_heights.(i') <- h1 + h2;
    Geometry.change_split geo (n - 1) (Some (i', +1));
    rotate_sections st i (-1);
  )


(* Generic abstraction *)

(*
(* Because we cannot define a bounded abstract type attr < Data.any_attr
 * in the signature, we have to encode the existential quantification. *)
type modifyer = {f : 'a. ([< Data.any_attr_ex > `Custom] as 'a) Library.view -> 'a list -> unit}
*)

module type View =
sig
  open Data

  type t
  type table

  module Select :  (* ops on the target table *)
  sig
    val length : table -> int
    val num_selected : table -> int
    val select_all : table -> unit
    val deselect_all : table -> unit
    val select_invert : table -> unit
  end

  val name : string
  val it : t
  val sec_opt : section option
  val tab : table
  val is_same : bool
  val focus : State.t -> unit
  val area : Ui.area
  val is_grid : bool
  val line : int
  val page : int
  (*val deselect_other : unit -> unit*)
  val refresh_deps : t -> unit

(*
  val modify_view : (modifyer -> unit) option
  val view_mode : attr Library.view option
  val attrs : attr list
  val diff_attrs : attr list -> attr list -> attr list
*)
  (* Ops on the underlying tracks table *)

  val length : t -> int
  val tracks : t -> track array
  val table : t -> (track, Cache.t) Table.t
  val save_playlist : t -> unit

  val num_selected : t -> int
  val first_selected : t -> int option
  val is_selected : t -> int -> bool
  val selected : t -> track array
  val select_all : t -> unit
  val deselect_all : t -> unit
  val select_invert : t -> unit
(*  val select : t -> int -> int -> unit*)
(*  val deselect : t -> int -> int -> unit*)

  val insert : t -> int -> track array -> unit
  val replace_all : t -> track array -> unit
  val replace_map : t -> track Map.t -> bool -> unit
  val remove_all : t -> unit
  val remove_selected : t -> unit
  val remove_unselected : t -> unit
  val remove_invalid : t -> bool -> unit
  val remove_duplicates : t -> bool -> unit
(*  val move_selected : t -> int -> unit*)
  val reverse_selected : t -> unit
  val reverse_all : t -> unit
  val reorder_all : t -> unit
  val undo : t -> unit
  val redo : t -> unit
end

type view = (module View)

let playlist_view (st : state) : view =
  let (module WindowUi) = Option.get st.layout in
  (module struct
    let name = "playlist"
    include Playlist
    module Select = Playlist
    type table = t
    let is_same = true
    let it = st.playlist
    let tab = st.playlist
    let sec_opt = None
    let focus = State.focus_playlist
    let area = WindowUi.Playlist.area
    let is_grid = false
    let line = 1
    let page = Ui.rich_table_page st.geometry.ui area WindowUi.Playlist.style
    (*let deselect_other () = Library.deselect_all st.library*)
    let refresh_deps = ignore
(*
    let modify_view = Some (fun {f} -> f it.view Data.track_attrs)
*)
(*
    let view_mode = Some it.view
    let attrs = List.filter (fun a -> a <> `Pos && a <> `Name) Data.track_attrs
    let diff_attrs = Data.diff_attrs
*)
  end)

let tracks_view (st : state) (sec : section) : view =
  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
  (module struct
    let name = "tracks"
    include Library
    type t = section
    module Select = Library
    type table = section
    let is_same = true
    let it = sec
    let tab = sec
    let sec_opt = Some sec
    let focus st = State.focus_library st sec.tracks
    let area =
      let open SectionUi.View in
      if st.geometry.lower_shown.(sec.index) then Lower.area else Left.area
    let is_grid =
      Option.exists (fun (dir : dir) ->
        dir.observer.(sec.index).views.tracks.shown = Some `Grid
      ) it.current
    let line, page =
      let open SectionUi.View in
      if is_grid then
        let n, m = Ui.grid_table_page st.geometry.ui area grid_style in
        n, n * m
      else
        1, Ui.rich_table_page st.geometry.ui area style
    (*let deselect_other () = Playlist.deselect_all st.playlist*)
    let refresh_deps = ignore
(*
    let modify_view =
      Option.map (fun (dir : dir) {f} ->
        f dir.view.tracks Data.track_attrs
      ) it.current
*)
(*
    let view_mode = Option.map (fun (dir : dir) -> dir.view.tracks) it.current
    let attrs = Data.track_attrs
    let diff_attrs = Data.diff_attrs
*)
  end)

let albums_view (st : state) (sec : section) : view =
  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
  (module struct
    let name = "albums"
    include Library
    type t = section
    module Select = Table
    type table = (Data.album, Cache.t) Table.t
    let is_same = false
    let it = sec
    let tab = sec.albums
    let sec_opt = Some sec
    let focus st = State.focus_library st tab
    let area =
      let open SectionUi.View in
      if st.geometry.right_shown.(sec.index) then Right.area else Left.area
    let is_grid =
      Option.exists (fun (dir : dir) ->
        dir.observer.(sec.index).views.albums.shown = Some `Grid
      ) it.current
    let line, page =
      let open SectionUi.View in
      if is_grid then
        let n, m = Ui.grid_table_page st.geometry.ui area grid_style in
        n, n * m
      else
        1, Ui.rich_table_page st.geometry.ui area style
    (*let deselect_other = ignore*)
    let refresh_deps sec = Library.refresh_tracks sec
(*
    let modify_view =
      Option.map (fun (dir : dir) {f} ->
        f dir.observer.albums Data.album_attrs
      ) it.current
*)
(*
    let view_mode = Option.map (fun (dir : dir) -> dir.observer.albums) it.current
    let attrs = Data.album_attrs
    let diff_attrs = Data.diff_attrs
*)
  end)

let artists_view (st : state) (sec : section) : view =
  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
  (module struct
    let name = "artists"
    include Library
    type t = section
    module Select = Table
    type table = (Data.artist, Cache.t) Table.t
    let is_same = false
    let it = sec
    let tab = sec.artists
    let sec_opt = Some sec
    let focus st = State.focus_library st tab
    let area = SectionUi.View.Left.area
    let is_grid = false
    let line, page =
      1, Ui.rich_table_page st.geometry.ui area SectionUi.View.style
    (*let deselect_other = ignore*)
    let refresh_deps sec = Library.refresh_albums_tracks sec
(*
    let modify_view =
      Option.map (fun (dir : dir) {f} ->
        f dir.observer.artists Data.artist_attrs
      ) it.current
*)
(*
    let view_mode = Option.map (fun (dir : dir) -> dir.observer.artists) it.current
    let attrs = Data.artist_attrs
    let diff_attrs = Data.diff_attrs
*)
  end)


(* Drag & Drop *)

let update_control (st : state) =
  if Control.switch_if_empty st.control (Playlist.current_opt st.playlist) then
    Library.dirty_all st.library  (* current song has changed *)

let iter_visible_sections (st : state) f =
  for i = 0 to st.geometry.library_split - 1 do
    if st.geometry.log_shown <> Some i then f st.library.sections.(i)
  done


let current_is_grid (sec : section) =
  match sec.current with
  | None -> false
  | Some dir -> dir.observer.(sec.index).views.tracks.shown = Some `Grid

let drag (st : state) table_drag (module View : View) =
  let geo = st.geometry in
  let tab = View.table View.it in
  (* Drag over table: highlight target entry *)
  Ui.delay geo.ui (fun () -> table_drag tab)

let drag_on_playlist (st : state) =
  let (module WindowUi) = Option.get st.layout in
  if Geometry.playlist_shown st.geometry then
    drag st WindowUi.Playlist.drag (playlist_view st)

let library_drag (st : state) (sec : section) =
  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
  let geo = st.geometry in
  let drag, grid_drag =
    SectionUi.View.(
      if geo.lower_shown.(sec.index) then Lower.drag () else
      if geo.right_shown.(sec.index) then Right.drag () else
      Left.drag ()
    )
  in
  if current_is_grid sec then grid_drag else drag

let drag_on_tracks_error (st : state) (sec : section) =
  if Library.current_is_playlist sec then
  (
    let msg =
      if sec.search.text <> "" then
        "Playlist view is filtered by search"
      else if Table.(has_selection sec.artists || has_selection sec.albums) then
        "Playlist view is filtered by artist or album"
      else
        "Playlist view is not ordered"
    in Library.error st.library (Some sec) msg 
  )

let drag_on_tracks (st : state) (sec : section) =
  if Geometry.library_shown st.geometry then
  (
    if Library.current_is_plain_playlist sec then
      let (module WindowUi) = Option.get st.layout in
      drag st (library_drag st sec) (tracks_view st sec)
    else
      drag_on_tracks_error st sec
  )

let drop (st : state) tracks table_mouse (module View : View) =
  if tracks <> [||] then
  (
    let view = View.it in
    let tab = View.table view in
    Option.iter (fun (pos_opt, _) ->
      (* Drop onto table: send tracks there *)
      let pos = Option.value pos_opt ~default: (Table.length tab) in
      View.insert view pos (Track.copy_array tracks);
      State.defocus_all st;
      View.focus st;
      update_control st;
    ) (table_mouse tab)
  )

let drop_on_playlist (st : state) tracks =
  let (module WindowUi) = Option.get st.layout in
  if Geometry.playlist_shown st.geometry then
    drop st tracks (WindowUi.Playlist.mouse [||]) (playlist_view st)

let library_mouse (st : state) (sec : section) =
  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
  let geo = st.geometry in
  let mouse, grid_mouse =
    SectionUi.View.(
      if geo.lower_shown.(sec.index) then Lower.mouse () else
      if geo.right_shown.(sec.index) then Right.mouse () else
      Left.mouse ()
    )
  in
  if current_is_grid sec then grid_mouse else mouse [||]

let drop_on_tracks (st : state) sec tracks =
  if Geometry.library_shown st.geometry
  && Library.current_is_plain_playlist sec then
    drop st tracks (library_mouse st sec) (tracks_view st sec)


let drag_on_browser (st : state) (sec : section) =
  let geo = st.geometry in
  if geo.library_shown then
  (
    let browser = sec.browser in
    let (module WindowUi) = Option.get st.layout in
    let (module SectionUi) = WindowUi.Library.sections.(sec.index) in

    Option.iter (function
      | (Some i, _)->
        let dir = browser.entries.(i) in
        if Data.is_playlist dir then
        (
          (* Drag over browser playlist entry: highlight target entry *)
          Ui.delay geo.ui (fun () -> SectionUi.Browser.drag `Inside browser)
        )
      | _ -> ()
    ) (SectionUi.Browser.mouse [||] browser)
  )

let drop_on_browser (st : state) (sec : section) tracks =
  let geo = st.geometry in
  if geo.library_shown then
  (
    let browser = sec.browser in
    let (module WindowUi) = Option.get st.layout in
    let (module SectionUi) = WindowUi.Library.sections.(sec.index) in

    Option.iter (function
      | (Some i, _) ->
        let dir = browser.entries.(i) in
        if Data.is_playlist dir then
        (
          (* Drop onto playlist browser entry: send tracks there *)
          (* Since the dir might not be selected, and updating views is
           * asynchronous, write to file directly *)
          (try
            let s = File.load `Bin dir.path in
            let s' = Track.to_m3u (Array.append (Track.of_m3u s) tracks) in
            File.save `Bin dir.path s'
          with exn ->
            Storage.log_exn "file" exn ("modifying playlist " ^ dir.path)
          );
          if Library.selected_dir sec = Some i then
          (
            Library.deselect_dir sec;  (* force reload *)
            Library.select_dir sec i;
            (*if st.playlist.table.focus then Library.deselect_all lib;*)
            Library.refresh_artists_albums_tracks sec;
          );
        )
      | _ -> ()
    ) (SectionUi.Browser.mouse [||] browser)
  )


let drag_on_log (st : state) (log : Log.t) =
  let (module WindowUi) = Option.get st.layout in
  let module LogUi = WindowUi.Library.Log in
  Option.iter (function
    | (Some i, _) ->
      if log.on_drop log i <> None then
        Ui.delay st.geometry.ui (fun () -> LogUi.drag `Inside log.table)
    | _ -> ()
  ) (LogUi.mouse [||] log.table)

let drop_on_log (st : state) (log : Log.t) tracks =
  let (module WindowUi) = Option.get st.layout in
  let module LogUi = WindowUi.Library.Log in
  Option.iter (function
    | (Some i, _) ->
      Option.iter (fun f ->
        f (Array.map (fun (track : Data.track) -> track.path) tracks)
      ) (log.on_drop log i)
    | _ -> ()
  ) (LogUi.mouse [||] log.table)


let drag_on_library (st : state) =
  iter_visible_sections st (fun sec ->
    drag_on_browser st sec;
    drag_on_tracks st sec;
  );
  Option.iter (drag_on_log st) st.library.log

let drop_on_library (st : state) tracks =
  iter_visible_sections st (fun sec ->
    drop_on_browser st sec tracks;
    drop_on_tracks st sec tracks;
  );
  Option.iter (fun log ->
    drop_on_log st log tracks;
  ) st.library.log


let droppable_on_playlist (st : state) =
  let (module WindowUi) = Option.get st.layout in
  Geometry.playlist_shown st.geometry &&
    WindowUi.Playlist.mouse [||] st.playlist.table <> None

let droppable_on_section (st : state) (sec : section) =
  sec.index < st.geometry.library_split &&
  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
  (
    Library.current_is_plain_playlist sec &&
      library_mouse st sec sec.tracks <> None
    ||
    match SectionUi.Browser.mouse [||] sec.browser with
    | Some (Some i, _) -> Data.is_playlist sec.browser.entries.(i)
    | _ -> false
  )

let droppable_on_library (st : state) =
  Geometry.library_shown st.geometry &&
    Array.exists (droppable_on_section st) st.library.sections

let droppable_on_log (st : state) (log : Log.t) =
  let (module WindowUi) = Option.get st.layout in
  let module LogUi = WindowUi.Library.Log in
  Option.exists (function
    | (Some i, _) -> log.on_drop log i <> None
    | _ -> false
  ) (LogUi.mouse [||] log.table)

let set_drop_cursor (st : state) outside =
  let geo = st.geometry in
  let win = Ui.window geo.ui in
  let lib = st.library in
  let (module WindowUi) = Option.get st.layout in
  let droppable =
    droppable_on_playlist st ||
    droppable_on_library st ||
    Option.exists (droppable_on_log st) lib.log
  in
  Api.Mouse.set_cursor win (if droppable then `Point else `Blocked);
  if outside then
  (
    Ui.delay geo.ui (fun () ->
      let mx, my = Api.Mouse.pos win in
      let color = `Trans (`White, 0xb0) in
      let r = Geometry.smin geo 10 in
      let h = Geometry.smin geo 20 in
      let w = Geometry.smin geo 2 in
      Api.Draw.fill_circ win (mx - r) (my - (r * 3/4)/2) r (r * 3/4) color;
      Api.Draw.fill_rect win (mx - w) (my - h) w h color;
(*
      for i = 0 to 3 do
       let r = Geometry.smin geo (6 + 3 * i) in
       Api.Draw.fill_ring win (mx - r) (my - r) (2 * r) 2 color
      done
*)
    )
  )


let expand_paths (st : state) sec_opt paths =
  let tracks = ref [] in
  let add_track (track : Data.track) =
    tracks := track :: !tracks
  in
  let add_playlist path =
    let items = M3u.load M3u.Native path in
    List.iter (fun item -> add_track (Track.of_m3u_item item)) items
  in
  let add_viewlist path =
    let s = File.load `Bin path in
    match Query.parse_query s with
    | Error msg -> Library.error st.library sec_opt msg
    | Ok query ->
      let _, _, tracks' =
        Query.exec query
          (fun track -> false, false, not (Data.is_separator track))
          st.library.root
      in
      let n = Array.length tracks' in
      let tracks'' = List.init n (fun i -> tracks'.(n - i - 1)) in
      tracks := if !tracks = [] then tracks'' else tracks'' @ !tracks
  in
  let rec add_path path =
    try
      if File.exists_dir path then
        Array.iter (fun file ->
          add_path File.(path // file)
        ) (File.read_dir path)
      else if Data.is_playlist_path path then
        add_playlist path
      else if Data.is_viewlist_path path then
        add_viewlist path
      else if Data.is_track_path path then
        add_track (Data.make_track path)
    with Sys_error _ -> ()
  in
  List.iter add_path paths;
  Array.of_list (List.rev !tracks)

let external_drop drop_on (st : state) sec_opt =
  let dropped = Api.Files.dropped (Ui.window st.geometry.ui) in
  if dropped <> [] then
    drop_on st (expand_paths st sec_opt dropped)

let external_drop_on_playlist st =
  external_drop drop_on_playlist st None
let external_drop_on_tracks st sec =
  external_drop (fun st -> drop_on_tracks st sec) st (Some sec)
let external_drop_on_log st log =
  external_drop (fun st -> drop_on_log st log) st None


type queue_mode = [`Jump | `Queue | `QueueAndJump | `Replace]

let queue_on_playlist' (st : state) (tracks : Data.track array) mode =
  if tracks <> [||] then
  (
    let entries = st.playlist.table.entries in
    let rec find i n =
      if n = Array.length tracks then i else
      if i + n = Array.length entries then (append (); i + n) else
      if entries.(i + n).path = tracks.(n).path then find i (n + 1) else
      find (i + 1) 0
    and append () =
      Mutex.protect st.playlist.table.mutex (fun () ->
        Playlist.append st.playlist tracks;
        (*Playlist.deselect_all st.playlist;  (* avoid double selection *)*)
      );
      ignore (Control.switch_if_empty st.control (Some tracks.(0)));
    and jump i =
      Playlist.jump st.playlist i;
      Control.switch st.control tracks.(0);
      Control.play st.control;
      if st.layout <> None then  (* can't use Option.iter for typing reasons *)
      (
        let (module WindowUi) = Option.get st.layout in
        Playlist.adjust_scroll st.playlist
          WindowUi.Playlist.(Ui.rich_table_page st.geometry.ui area style)
      )
    in
    (match mode with
    | `Jump ->
      (* Double-click: jump in playlist *)
      jump (find 0 0)
    | `Queue ->
      (* Command-Double-click: queue playlist *)
      append ();
    | `QueueAndJump ->
      (* External queue: queue playlist and jump if not playing *)
      append ();
      let status = Control.status st.control in
      if status = `Stopped || status = `Ejected then
        jump (Playlist.length st.playlist - Array.length tracks)
    | `Replace ->
      (* Triple-click: replace playlist *)
      Mutex.protect st.playlist.table.mutex (fun () ->
        Playlist.replace_all st.playlist tracks;
        (*Playlist.deselect_all st.playlist;  (* avoid double selection *)*)
      );
      jump 0;
    );
    Library.dirty_all st.library;  (* current song has changed *)
  )

let queue_on_playlist st tracks mode =
  queue_on_playlist' st (Track.copy_array tracks) mode

let external_queue_on_playlist st paths mode =
  queue_on_playlist' st (expand_paths st None paths) mode


(* Web search menus *)

let replace_punct = function
  | '.' | '_' as c -> c
  | '\x00'..'@' | '['..'`' | '{'..'\x7f' -> ' '
  | c -> c

let search_of_name name =
  name |> String.map replace_punct |>
  String.split_on_char ' ' |> List.filter ((<>) "")

let web_search_entries (st : state) searches : _ iarray =
  if searches = [] then [||] else
  let search = String.concat " " (List.concat_map search_of_name searches) in
  let c = Ui.text_color st.geometry.ui in
  Iarray.of_list @@
  List.filter_map (fun url ->
    let url' =
      if String.starts_with ~prefix: "https://" url then url else
      if String.starts_with ~prefix: "http://" url then url else
      "https://" ^url
    in
    Option.map (fun host ->
      `Entry (c, "Search on " ^ host, Layout.KeyBind.na, true),
      fun () ->
        let search' =
          Uri.pct_encode (String.replace_all ~sub: " " ~by: "+" search) in
        let url'' = String.replace_all ~sub: "%s" ~by: search' url' in
        Api.Web.browse url''
    ) (Uri.host (Uri.of_string url'))
  ) st.config.web_searches


(* Playlist modification *)

type ('dir, 'pl, 'item) pl_ops =
{
  iter_dir : ('dir -> unit) -> 'dir -> unit;
  is_pl : 'dir -> bool;
  show_path : bool;  (* whether to show path column in log *)
  editable : bool;
  dir_path : 'dir -> path;
  load : 'dir -> 'pl;
  save : 'dir -> 'pl -> 'pl -> unit;
  nth_item : 'pl -> int -> 'item;
  mapi_items : (int -> 'item -> 'item) -> 'pl -> 'pl;
  exists2_items : ('item -> 'item -> bool) -> 'pl -> 'pl -> bool;
  item_path : 'item -> path;
  set_item_path : 'item -> path -> 'item;
  set_item : 'item -> Data.track -> 'item;
  final : bool -> unit;
}

type ('pl, 'item) log_extend_ops =
{
  extend_info : string -> unit;
  extend_ok : bool -> unit;
  extend_modifications : 'pl -> unit;
  extend_log : Api.color -> int -> path -> path -> path list -> unit;
}

type ('pl, 'item) log_update_ops =
{
  update_info : string -> unit;
  update_ok : bool -> unit;
  update_modifications : 'item -> unit;
  update_log :
    Api.color -> path -> path list -> Api.color -> path list -> unit;
}

exception Cancel

let protect path f =
  try f ()  with
  | Cancel -> raise Cancel  (* propagate *)
  | exn -> Storage.log_exn "file" exn ("modifying playlist " ^ path)

let error_flash (st : state) =
  let (module WindowUi) = Option.get st.layout in
  WindowUi.Library.Log.error_box ()

let modify ops (st : state) sec_opt dir on_start on_pl on_click on_drop menu =
  ignore (Domain.spawn (fun () ->
    let modifications = ref Map.empty in
    let started = ref None in
    let ready = ref false in

    let pos_col, from_col, to_col = if ops.show_path then 1, 2, 3 else 0, 1, 2 in
    let header1 : _ iarray = if ops.show_path then [|"Playlist"|] else [||] in
    let heading = Iarray.append header1 [|"#"; "Entry"; "Replacement"|], [] in
    let align : _ iarray = [|`Left; `Right; `Left; `Left|] in
    let columns = Iarray.combine st.geometry.repair_log_columns align in
    let columns, mk_columns =
      if ops.show_path then columns, Fun.id else
      Iarray.sub columns ~pos: 1 ~len: (Iarray.length columns - 1),
      Iarray.append [|Iarray.get st.geometry.repair_log_columns 0|]
    in

    let entry c ss =
      let ss' = if ops.show_path then ss else List.tl ss in
      c, Iarray.map (fun s -> `Text s) (Iarray.of_list ss')
    in
    let super_entry c pl pos p p' =
      assert (p <> "");
      entry c [pl; Data.string_of_pos (pos + 1); p; p']
    in
    let sub_entry c p' =
      entry c [""; ""; ""; p']
    in
    let is_sub_entry log i =
      Log.text log i from_col = ""
    in
    let find_super_entry log i =
      let j = ref i in
      while is_sub_entry log !j do decr j done;
      !j
    in
    let find_sub_entry log i p' =
      assert (not (is_sub_entry log i));
      let found = ref false in
      let j = ref (i + 1) in
      while not !found && !j < Log.length log && is_sub_entry log !j do
        found := (Log.text log !j to_col = p');
        incr j;
      done;
      if !found then Some (!j - 1) else None
    in
    let pl_path_pos log i =
      assert (not (is_sub_entry log i));
      (if ops.show_path then Log.text log i 0 else ops.dir_path dir),
      Data.pos_of_string (Log.text log i pos_col) - 1
    in
    let item_path log i =
      Log.text log i from_col
    in
    let item_path' log i =
      Log.text log i to_col
    in
    let extend_log log pl c pos p p' subs =
      let entries = super_entry c pl pos p p' :: List.map (sub_entry c) subs in
      Log.append log (Array.of_list entries)
    in
    let update_log log i pl pos p c1 p' remove_subs c2 add_subs =
      assert (not (is_sub_entry log i));
      Log.update log i (super_entry c1 pl pos p p');
      Table.deselect_all log.table;
      Table.select log.table i i;
      List.iter (fun p' ->
        Option.iter (fun j -> Log.remove log j 1) (find_sub_entry log i p')
      ) remove_subs;
      Log.insert log (i + 1) (Array.of_list
        (List.filter_map (fun p' ->
          (* Suppress if sub entry already exists *)
          match find_sub_entry log i p' with
          | None -> Some (sub_entry c2 p')
          | Some _ -> None
        ) add_subs)
      );
    in

    let extend_modifications pl dir items items' =
      modifications := Map.add pl (dir, items, items') !modifications
    in
    let update_modifications pl pos item'' =
      modifications :=
        Map.update pl (Option.map (fun (dir, items, items') ->
          let items'' = ops.mapi_items
            (fun i item' -> if i = pos then item'' else item') items' in
          (dir, items, items'')
        )) !modifications
    in

    let close b (log : Log.t) =
      st.geometry.repair_log_columns <- mk_columns (Iarray.map fst log.columns);
      Library.end_log st.library;
      st.geometry.log_shown <- None;
(*
      if st.geometry.library_split = Library.max_sections then
        library_split_at st (Library.max_sections - 1);
*)
      ops.final b;
    in

    let handle log f j =
      if not !ready then (error_flash st; None) else
      let i = find_super_entry log j in
      let pl, pos = pl_path_pos log i in
      let dir', items, items' = Map.find pl !modifications in
      let logops =
        { update_info = (fun s -> log.info <- s);
          update_ok = (fun b -> log.ok <- b);
          update_modifications = update_modifications pl pos;
          update_log = update_log log i pl pos (item_path log i);
        }
      in
      Some (
        (pl, i),
        f logops (Option.get !started) pl pos
          (ops.nth_item items pos) (i <> j) (Log.color log i)
          (ops.item_path (ops.nth_item items' pos)) (item_path' log j)
      )
    in

    let log = Log.make (Some heading) columns (close true)
      (fun log j ->  (* on_click *)
        if not (Api.Mouse.is_released `Left) then
          ignore (handle log on_click j)
      )
      (fun log j ->  (* on_drop *)
        Option.join (Option.map snd (handle log on_drop j))
      )
      (fun log (j_opt, _) ->  (* on_menu *)
        Option.iter (fun j ->
          handle log menu j |> Option.iter (fun ((pl, i), menu) ->
            Table.deselect_all log.table;
            Table.select log.table j j;
            let lib = st.library in
            let text1 = Log.text log i from_col in
            let text = if text1 <> "" then text1 else Log.text log i to_col in
            let search = search_of_name File.(remove_extension (name text)) in
            let c = Ui.text_color st.geometry.ui in
            Run_popup.command_menu st (Iarray.concat
            [
              menu;
              if menu = [||] then [||] else
              [|
                `Separator, ignore;
              |];
              if not ops.show_path then [||] else
              [|
                `Entry (c, "Show Playlist", Layout.KeyBind.na, true),
                (fun () ->
                  let dir_opt = Library.find_dir lib pl in
                  Option.iter (fun dir ->
                    let sec = Option.value sec_opt ~default: lib.sections.(0) in
                    Library.fold_dir sec dir false;
                    Option.iter (Library.select_dir sec)
                      (Library.find_entry_dir sec dir);
                  ) dir_opt;
                  close false log;
                );
                `Separator, ignore;
              |];
              Iarray.init (Iarray.length lib.root.children + 1) (fun k ->
                let dir =
                  if k = 0 then lib.root else
                  Iarray.get lib.root.children (k - 1)
                in
                `Entry (c, "Search in " ^ dir.name, Layout.KeyBind.na, true),
                fun () ->
                  if st.geometry.library_split < Library.max_sections then
                    library_split_at st (Option.get st.geometry.log_shown);
                  let i = if st.geometry.log_shown = Some 0 then 1 else 0 in
                  let sec = lib.sections.(i) in
                  Option.iter (Library.select_dir sec)
                    (Library.find_entry_dir sec dir);
                  Library.set_search sec
                    (String.concat " " (List.map Query.quote search));
(*
                  let sec = Option.value sec_opt ~default: lib.sections.(0) in
                  Option.iter (Library.select_dir sec)
                    (Library.find_entry_dir sec dir);
                  Library.set_search sec
                    (String.concat " " (List.map Query.quote search));
                  close false log;
*)
              );
              match web_search_entries st search with
              | [||] -> [||]
              | entries -> Iarray.append [|`Separator, ignore|] entries
            ])
          )
        ) j_opt
      )
    in

(*
    if sec_opt = None && st.geometry.library_split < Library.max_sections then
      library_split_at st (st.geometry.library_split + 1);
*)
    let log_sec =
      Option.value sec_opt
        ~default: st.library.sections.(st.geometry.library_split - 1)
    in
    st.geometry.log_shown <- Some log_sec.index;
    State.focus_library st log.table;
    Library.start_log st.library log;
    if sec_opt = None then
    (
      Option.iter (fun dir ->
        Option.iter (fun parent ->
          Library.fold_dir log_sec parent false;
          Option.iter (Library.select_dir log_sec)
            (Library.find_entry_dir log_sec dir);
        ) (Library.find_parent st.library dir)
      ) (Library.find_dir st.library (ops.dir_path dir))
    );

(*
    let rec playlist_names (dir : dir) =
      match dir.parent with
      | None -> []
      | Some parent ->
        dir.name ::
        playlist_names (Option.get (Library.find_dir st.library parent))
    in
    let playlist = String.concat "/" (List.rev (playlist_names dir)) in
*)
    try
      let started' = on_start log in
      started := Some started';

      let info = ref "" in
      ops.iter_dir (fun dir ->
        if log.cancel then raise Cancel;
        let pl = ops.dir_path dir in
        let spin () = log.info <- (*!info ^ " " ^*) spin st ^ " " ^ pl in
        spin ();
        if ops.is_pl dir then
        (
          protect pl (fun () ->
            let items = ops.load dir in
            let logops =
              { extend_info = (fun s -> info := s; spin ());
                extend_ok = (fun b -> log.ok <- b);
                extend_modifications = extend_modifications pl dir items;
                extend_log = extend_log log pl;
              }
            in
            on_pl logops started' pl items
          )
        )
      ) dir;
      log.info <- !info;

      ready := true;
      if !modifications = Map.empty then
      (
        log.info <- "No playlist repairs needed";
        Library.error st.library (Some log_sec) "";
      )
      else
      (
        log.on_completion <- (fun log ->
          log.completed <- false;
          Library.error st.library (Some log_sec) "";
          (try
            Map.iter (fun path (dir, items, items') ->
              if log.cancel then raise Cancel;
              protect path (fun () -> ops.save dir items items');
            ) !modifications;
          with Cancel ->
            Library.error st.library (Some log_sec) "Playlist repairs aborted"
          );

          close true log;

          (*Option.iter Library.refresh_artists_albums_tracks sec_opt;*)
          let path = ops.dir_path dir in
          if path <> "" then
          (
            Option.iter (fun dir ->
              Library.rescan_dirs st.library `Quick [|dir|];
            ) (Library.find_dir st.library path)
          );
        );
        log.completed <- true;
      )
    with Cancel ->
      Library.error st.library (Some log_sec) "Playlist repairs aborted"
  ))

let modify_simple f ops (st : state) sec dir =
  let count = ref 0 in
  modify ops st sec dir
    ignore  (* on_start *)
    (fun (logops : _ log_extend_ops) () path items ->  (* on_pl *)
      let old_count = !count in
      let items' =
        ops.mapi_items (fun i item ->
          let path = ops.item_path item in
          let path' = f (File.dir path) path in
          if path = path' then item else
          (
            incr count;
            logops.extend_log (Ui.text_color st.geometry.ui) i path path' [];
            logops.extend_info (fmt "%d entries to be updated" !count);
            ops.set_item_path item path'
          )
        ) items
      in
      if !count <> old_count then
      (
        logops.extend_modifications items';
        logops.extend_ok true;
      )
    )
    (fun _ _ _ _ _ _ _ _ _ -> ())  (* on_click *)
    (fun _ _ _ _ _ _ _ _ _ -> None)  (* on_drop *)
    (fun _ _ _ _ _ _ _ _ _ -> [||])  (* menu *)

let modify_absolute st = modify_simple M3u.absolute_path st
let modify_relative st = modify_simple M3u.relative_path st
let modify_driveless st = modify_simple M3u.driveless_path st
let modify_portable st =
  modify_simple (fun dir path -> M3u.portable_path (M3u.relative_path dir path)) st

let modify_repair ops (st : state) sec dir =
  let success, fail, fuzzy = ref 0, ref 0, ref 0 in
  let success_color = Ui.text_color st.geometry.ui in
  let fuzzy_color = Ui.warn_color st.geometry.ui in
  let fail_color = Ui.error_color st.geometry.ui in
  let info () =
    let ss =
      (if !success = 0 then [] else [fmt "%d entries repairable" !success]) @
      (if !fuzzy = 0 then [] else [fmt "%d entries unresolved" !fuzzy]) @
      (if !fail = 0 then [] else [fmt "%d entries not found" !fail])
    in String.concat ", " ss
  in
  let unpick logops _map _base_path item c item_path' =
    assert (c = success_color);
    decr success; incr fuzzy;
    if !success = 0 then logops.update_ok false;
    logops.update_info (info ());
    logops.update_log fuzzy_color "(skipping)" [] fuzzy_color [item_path'];
    logops.update_modifications item;  (* map to itself *)
  in
  let pick logops map base_path item c item_path item_path' =
    if c <> success_color then
    (
      incr success; decr (if c = fuzzy_color then fuzzy else fail);
      logops.update_info (info ());
      logops.update_ok true;
    );
    logops.update_log success_color item_path' [item_path'] fuzzy_color
      (if ops.item_path item = item_path then [] else [item_path]);
    logops.update_modifications (ops.set_item_path item item_path');
  in
  let choices logops map base_path item c item_path item_paths' =
    match item_paths' with
    | [] -> ()
    | [item_path'] ->
      pick logops map base_path item c item_path item_path'
    | _ ->
      if c = fail_color then
      (
        incr fuzzy; decr fail;
        logops.update_info (info ());
      );
      logops.update_log fuzzy_color "(unresolved)" [] fuzzy_color item_paths'
  in
  let paste logops map base_path item c item_path =
    Option.iter (fun m3u ->
      let item_paths' =
        List.filter Data.is_track_path (M3u.(parse Native m3u)) in
      if item_paths' = [] then error_flash st else
      choices logops map base_path item c item_path item_paths'
    ) (Api.Clipboard.read (Ui.window st.geometry.ui))
  in
  let load logops map base_path item c item_path =
    Run_filesel.filesel st `File `Read "" "" (fun item_path' ->
      pick logops map base_path item c item_path item_path'
    )
  in
  modify ops st sec dir
    (fun log ->  (* on_start *)
      let map = Library.repair_map st.library (fun _ ->
        if log.cancel then raise Cancel;
        log.info <- spin st;
      ) in
      log.info <- "";
      map
    )
    (fun logops map pl items ->  (* on_pl *)
      let change = ref false in
      let items' =
        ops.mapi_items (fun i item ->
          let path = ops.item_path item in
          let item', color, path', paths' =
            match Library.repair_path map (File.dir pl) path with
            | `Ok -> item, Ui.text_color, path, []
            | `Replace track ->
              incr success; ops.set_item item track, Ui.text_color, track.path, []
            | `Missing -> incr fail; item, Ui.error_color, "(not found)", []
            | `Ambiguous tracks ->
              incr fuzzy; item, Ui.warn_color, "(ambiguous)",
                List.map (fun (track : Data.track) -> track.path) tracks
          in
          if path' <> path then
          (
            change := true;
            logops.extend_info (info ());
            logops.extend_log (color st.geometry.ui) i path path' paths';
          );
          item'
        ) items
      in
      if !change then logops.extend_modifications items';
      if !success <> 0 then logops.extend_ok true;
    )
    (fun logops map path _pos item sub c item_path item_path' ->  (* on_click *)
      let base_path = File.dir path in
      if sub then
        pick logops map base_path item c item_path item_path'
      else if c = success_color then
        unpick logops map base_path item c item_path
    )
    (fun logops map path _pos item sub c item_path item_path' ->  (* on_drop *)
      let base_path = File.dir path in
      if sub then
        None
      else
        Some (fun item_paths' ->
          choices logops map base_path item c item_path
            (Array.to_list item_paths')
        )
    )
    (fun logops map path _pos item sub c item_path item_path' ->  (* menu *)
      let base_path = File.dir path in
      let col = Ui.text_color st.geometry.ui in
      if sub then
      [|
        `Entry (col, "Pick as Replacement", Layout.KeyBind.na, true),
          (fun () -> pick logops map base_path item c item_path item_path');
      |]
      else if c = success_color then
      [|
        `Entry (col, "Skip", Layout.KeyBind.na, true),
          (fun () -> unpick logops map base_path item c item_path);
        `Entry (col, "Paste Replacement...", Layout.KeyBind.na,
          Api.Clipboard.read (Ui.window st.geometry.ui) <> None),
          (fun () -> paste logops map base_path item c item_path);
        `Entry (col, "Load Replacement...", Layout.KeyBind.na, true),
          (fun () -> load logops map base_path item c item_path);
      |]
      else
      [|
        `Entry (col, "Paste Replacement...", Layout.KeyBind.na,
          Api.Clipboard.read (Ui.window st.geometry.ui) <> None),
          (fun () -> paste logops map base_path item c item_path);
        `Entry (col, "Load Replacement...", Layout.KeyBind.na, true),
          (fun () -> load logops map base_path item c item_path);
      |]
    )


let modify_dir modify editable st sec dir =
  modify
  {
    iter_dir = Data.iter_dir;
    is_pl = Data.is_playlist;
    show_path = not (Data.is_playlist dir);
    editable;
    dir_path = (fun (dir : dir) -> dir.path);
    load = (fun (dir : dir) ->
      M3u.parse_ext M3u.Native (File.load `Bin dir.path)
    );
    save = (fun (dir : dir) _ items' ->
      File.save_safe `Bin dir.path (M3u.make_ext !Track.m3u_format items')
    );
    nth_item = List.nth;
    mapi_items = List.mapi;
    exists2_items = List.exists2;
    item_path = (fun (item : M3u.item) -> item.path);
    set_item_path = (fun (item : M3u.item) path -> {item with path});
    set_item = (fun (item : M3u.item) track -> {item with path = track.path});
    final = ignore;
  } st sec dir

let absolute_dir = modify_dir modify_absolute false
let relative_dir = modify_dir modify_relative false
let driveless_dir = modify_dir modify_driveless false
let portable_dir = modify_dir modify_portable false
let repair_dir = modify_dir modify_repair true

let modify_view modify editable (st : state) (module View : View) all =
  let lib_shown = Geometry.library_shown st.geometry in
  if not lib_shown then Run_control.toggle_library st;
  modify
  {
    iter_dir = (@@);
    is_pl = Fun.const true;
    show_path = false;
    editable;
    dir_path = Fun.const "";
    load = (fun (module View : View) ->
      View.(if all then tracks it else selected it)
    );
    save = (fun (module View : View) tracks tracks' ->
      let map = ref Map.empty in
      Array.iter2 (fun (track : Data.track) (track' : Data.track) ->
        if track.path <> track'.path then map := Map.add track.path track' !map
      ) tracks tracks';
      View.(replace_map it !map all);
      View.(save_playlist it);
    );
    nth_item = Array.get;
    mapi_items = Array.mapi;
    exists2_items = Array.exists2;
    item_path = (fun (track : Data.track) -> track.path);
    set_item_path = (fun (track : Data.track) path -> {track with path});
    set_item = (fun (track : Data.track) track' ->
      {track' with pos = track.pos; playlist = track.playlist});
    final = (fun b ->
      if b && not lib_shown then Run_control.toggle_library st;
      View.focus st;
      let tab = View.(table it) in
      Option.iter (fun i ->
        Table.adjust_vscroll tab i View.line View.page;
      ) (Table.first_selected tab)
    );
  } st View.sec_opt (module View : View)

let absolute_view = modify_view modify_absolute false
let relative_view = modify_view modify_relative false
let driveless_view = modify_view modify_driveless false
let portable_view = modify_view modify_portable false
let repair_view = modify_view modify_repair true


(* Edit Operations *)

let rec array_existsi f a = array_existsi' f a 0
and array_existsi' f a i =
  i <> Array.length a && (f i a.(i) || array_existsi' f a (i + 1))

let visible_pl (st : state) _ =
  Geometry.playlist_shown st.geometry
let visible_sec (st : state) (sec : section) =
  Geometry.library_shown st.geometry &&
  sec.index < st.geometry.library_split &&
  st.geometry.log_shown <> Some sec.index
let visible_both (st : state) sec =
  visible_pl st () && visible_sec st sec
let visible_lib (st : state) (module View : View) =
  Geometry.library_shown st.geometry &&
  Option.exists (visible_sec st) View.sec_opt

let accessible_pl st (module View : View) =
  visible_pl st (module View : View) && View.(table it) == st.playlist.table
let accessible_lib st (module View : View) =
  visible_lib st (module View) && View.(table it) != st.playlist.table &&
  Option.exists (fun (sec : section) -> sec.current <> None) View.sec_opt
let accessible st view =
  accessible_pl st view || accessible_lib st view

let editable_pl st view =
  accessible_pl st view
let editable_lib st (module View : View) =
  accessible_lib st (module View) &&
  Option.exists (Library.current_is_playlist) View.sec_opt
let editable st view =
  accessible_pl st view || editable_lib st view

let all_editable st (module View : View) =
  editable_pl st (module View) ||
  editable_lib st (module View) &&
  Option.exists (fun (sec : section) ->
    not (Table.has_selection sec.artists) &&
    not (Table.has_selection sec.albums) &&
    sec.search.text = ""
  ) View.sec_opt


let adjust_vscroll st (module View : View) =
  Option.iter (fun pos ->
    Table.adjust_vscroll View.(table it) pos View.line View.page
  ) View.(first_selected it)


let separator_avail st view =
  all_editable st view
let separator st (module View : View) pos =
  View.(insert it) pos [|Data.make_separator ()|];
  (*View.deselect_other ();*)
  adjust_vscroll st (module View)

let remove_avail st (module View : View) =
  editable st (module View) && View.(num_selected it > 0)
let remove _st (module View : View) =
  View.(remove_selected it)

let crop_avail st (module View : View) =
  all_editable st (module View) &&
  View.(num_selected it > 0 && num_selected it < length it)
let crop _st (module View : View) =
  View.(remove_unselected it)

let wipe_avail all st (module View : View) =
  editable st (module View) &&
  array_existsi (fun i (track : Data.track) ->
    (all || View.(is_selected it i)) && track.status = `Absent
  ) View.(tracks it)
let wipe all _st (module View : View) =
  let tracks = View.(if all then tracks it else selected it) in
  Array.iter Track.update_if_undet tracks;
  View.(remove_invalid it all)

let dedupe_avail all st (module View : View) =
  editable st (module View) &&
  let mems = ref Set.empty in
  array_existsi (fun i (track : Data.track) ->
    (all || View.(is_selected it i)) &&
    Set.mem track.path !mems || (mems := Set.add track.path !mems; false)
  ) View.(tracks it)
let dedupe all _st (module View : View) =
  View.(remove_duplicates it all)

let repair_avail all (st : state) view =
  wipe_avail all st view
let repair all st view =
  repair_view st view all

let clear_avail st (module View : View) =
  all_editable st (module View) && View.(length it > 0)
let clear _st (module View : View) =
  View.(remove_all it)

let undo_avail st (module View : View) =
  editable st (module View) && !(View.(table it).undos) <> []
let undo (st : state) (module View : View) =
  adjust_vscroll st (module View);
  View.(undo it);
  adjust_vscroll st (module View);
  update_control st

let redo_avail st (module View : View) =
  editable st (module View) && !(View.(table it).redos) <> []
let redo (st : state) (module View : View) =
  adjust_vscroll st (module View);
  View.(redo it);
  adjust_vscroll st (module View);
  update_control st

let copy_avail st (module View : View) =
  accessible st (module View) && View.(Select.num_selected tab > 0)
let copy (st : state) (module View : View) =
  let s =
    Track.to_m3u View.((if num_selected it > 0 then selected else tracks) it) in
  Api.Clipboard.write (Ui.window st.geometry.ui) s;
  adjust_vscroll st (module View)

let cut_avail st view =
  copy_avail st view && remove_avail st view
let cut st view =
  copy st view;
  adjust_vscroll st view;
  remove st view

let paste_avail (st : state) view =
  all_editable st view && Api.Clipboard.read (Ui.window st.geometry.ui) <> None
let paste (st : state) (module View : View) =
  let s = Option.value (Api.Clipboard.read (Ui.window st.geometry.ui)) ~default: "" in
  let tracks = Track.of_m3u s in
  let found_proper =
    Array.exists (fun (track : Data.track) ->
      Data.is_track_path track.path
    ) tracks
  in
  if found_proper && tracks <> [||] then
  (
    let pos = Option.value View.(first_selected it) ~default: View.(length it) in
    View.(insert it) pos tracks;
    adjust_vscroll st (module View);
    (*View.deselect_other ();*)
    update_control st;
  )


let rec tracks_ordered (a : Data.track array) i =
  i = Array.length a || a.(i).pos = i && tracks_ordered a (i + 1)

let reorder_avail st (module View : View) =
  all_editable st (module View) && not (tracks_ordered View.(tracks it) 0)
let reorder st (module View : View) =
  View.(reorder_all it);
  adjust_vscroll st (module View)


let reverse_avail st (module View : View) =
  editable st (module View) && View.(num_selected it > 1)
let reverse st (module View : View) =
  View.(reverse_selected it);
  adjust_vscroll st (module View)

let reverse_all_avail st (module View : View) =
  all_editable st (module View) && View.(length it > 1)
let reverse_all _st (module View : View) =
  View.(reverse_all it)

let load_avail st (module View : View) =
  all_editable st (module View)
let load (st : state) (module View : View) =
  Run_filesel.filesel st `File `Read "" ".m3u" (fun path ->
    let tracks =
      Array.map Track.of_m3u_item (Array.of_list (M3u.load M3u.Native path)) in
    View.(replace_all it) tracks;
    View.(focus st);
    if View.(table it) == st.playlist.table then
    (
      Control.switch st.control tracks.(0);
      Control.play st.control;
      Library.dirty_all st.library;
    )
  )

let save_tracks st tracks =
  Array.iter Track.queue_update_if_undet tracks;
  Run_filesel.filesel st `File `Write "" ".m3u" (fun path ->
    let f () = File.save `Bin path (Track.to_m3u tracks) in
    if Array.for_all Track.is_updated tracks then
      f ()
    else
      ignore (Domain.spawn (fun () ->
        Array.iter (Track.await_update 0.001) tracks;
        f ();
      ))
  )

let save_avail (st : state) (module View : View) =
  accessible st (module View)
let save (st : state) (module View : View) =
  save_tracks st View.(tracks it)

let save_sel_avail (st : state) (module View : View) =
  save_avail st (module View : View) && View.(num_selected it > 0)
let save_sel (st : state) (module View : View) =
  save_tracks st View.(selected it)

let save_view_avail (st : state) (module View : View) =
  save_avail st (module View) && not st.playlist.table.focus &&
  Option.exists (fun (sec : section) ->
    sec.search.text <> "" ||
    Table.num_selected sec.artists > 0 ||
    Table.num_selected sec.albums > 0
  ) View.sec_opt
let save_view (st : state) (module View : View) =
  Option.iter (fun (sec : section) ->
    Option.iter (fun dir ->
      let m3v = Library.make_viewlist sec dir ^ "\n" in
      Run_filesel.filesel st `File `Write "" ".m3v" (fun path ->
       File.save `Bin path m3v
      ) 
    ) sec.current
  ) View.sec_opt


let target_section (st : state) (module View : View) =
  if View.sec_opt = None
  && st.geometry.library_split = 1 && st.geometry.log_shown = None then
    Some st.library.sections.(0)
  else
    View.sec_opt

let queue_avail (st : state) view =
  Option.exists (fun sec ->
    visible_both st sec &&
    Library.current_is_shown_playlist sec && Library.length sec > 0
  ) (target_section st view)
let queue (st : state) view replace =
  Option.iter (fun sec ->
    let tracks = Library.(if has_selection sec then selected else tracks) sec in
    Playlist.(if replace then replace_all else append) st.playlist
      (Track.copy_array tracks);
    (*if not st.playlist.table.focus then Playlist.deselect_all st.playlist;*)
    ignore (Control.switch_if_empty st.control (Some tracks.(0)))
  ) (target_section st view)

let inherit_avail (st : state) view =
  Option.exists (fun sec ->
    visible_both st sec &&
    Library.current_is_shown_playlist sec
  ) (target_section st view) &&
  Playlist.length st.playlist > 0
let inherit_ (st : state) view replace =
  Option.iter (fun sec ->
    if Library.current_is_shown_playlist sec then
    (
      let pl = st.playlist in
      let tracks = Playlist.(if has_selection pl then selected else tracks) pl in
      Library.(if replace then replace_all else append) sec
        (Track.copy_array tracks);
      (*if not st.library.tracks.focus then Library.deselect_all st.library;*)
      Library.clear_search sec;
    )
  ) (target_section st view)

let export_avail st (module View : View) =
  accessible st (module View) && View.(length it > 0)
let export with_pos st (module View : View) tracks =
  let paths = Array.map (fun (track : Data.track) -> track.path) tracks in
  Run_filesel.filesel st `Dir `Write "" "" (fun dir_path ->
    Domain.spawn (fun () ->
      let w = int_of_float (Float.log10 (float (Array.length paths))) + 1 in
      Array.iteri (fun i src ->
        let pos = if with_pos then fmt "%0*d - " w (i + 1) else "" in
        let dst = File.(dir_path // pos ^ name src) in
        try File.copy src dst with (Sys_error _ | Unix.Unix_error _) as exn ->
          Storage.log_exn "file" exn ("while exporting " ^ dst);
          Library.error st.library View.sec_opt
            ("Write error exporting file " ^ dst);
      ) paths
    ) |> ignore
  )


let rescan_avail st (module View : View) =
  accessible st (module View) && View.(length it > 0)
let rescan (st : state) tracks =
  Library.rescan_tracks st.library `Thorough tracks

let tag_avail st (module View : View) =
  accessible st (module View) && View.(length it > 0) &&
  try Unix.(access st.config.exec_tag [X_OK]); true
  with Unix.Unix_error _ -> false

let tag (st : state) tracks _additive =
  let paths = Array.map (fun (track : Data.track) -> track.path) tracks in
  Domain.spawn (fun () ->
    let paths' = List.filter File.exists (Array.to_list paths) in
    (* Work around command line limits, esp on Windows *)
    let rec pick len picked = function
      | [] -> picked, []
      | arg::args' as args ->
        let len' = len + String.length arg + 5 in
        if len > 0 && len' > st.config.exec_max_len then
          picked, args
        else
          pick len' (arg::picked) args'
    in
    let args = ref paths' in
    while !args <> [] do
      let flags = String.split_all ~sep: " " st.config.exec_tag_flags in
      let len = List.fold_left (+) 0 (List.map String.length flags) +
        5 * List.length flags in
      let picked, args' = pick len (List.rev flags) !args in
      args := args';
      exec st.config.exec_tag (List.rev picked)
    done
  ) |> ignore


let search_section (st : state) (module View : View) =
  if not st.geometry.library_shown then
    Run_control.toggle_library st;
  if st.geometry.library_split = 1 && st.geometry.log_shown <> None then
    library_split_at st 0;
  match View.sec_opt with
  | Some sec when st.geometry.log_shown <> Some sec.index -> sec
  | _ -> st.library.sections.(if st.geometry.log_shown = Some 0 then 1 else 0)

let search_avail st _view =
  true

let search st view =
  let sec = search_section st view in
  State.focus_edit st sec.search

let search_for_avail st view =
  search_avail st view

let search_for st view ss =
  let sec = search_section st view in
  State.focus_edit st sec.search;
  let s = String.concat " " (List.map Query.quote ss) in
  Library.set_search sec s


let select_all_avail _st (module View : View) =
  View.(Select.(num_selected tab < length tab))
let select_all (st : state) (module View : View) =
  View.(Select.select_all tab; refresh_deps it)

let select_none_avail _st (module View : View) =
  View.(Select.num_selected tab > 0)
let select_none (st : state) (module View : View) =
  View.(Select.deselect_all tab; refresh_deps it)

let select_invert_avail _st (module View : View) =
  View.(Select.num_selected tab > 0)
let select_invert (st : state) (module View : View) =
  View.(Select.select_invert tab; refresh_deps it)


(* Initiate Menus *)

(*
let _header_menu (st : state) (module View : View) (tab : _ Table.t) kind =
  Option.iter (fun modify -> modify {f = fun (view : _ Library.view) attrs ->
    if view.shown = Some `Table then
    (
      let current_attrs = Iarray.to_list (Iarray.map fst view.columns) in
      let unused_attrs = Data.diff_attrs attrs current_attrs in
      let used_attrs = Data.diff_attrs current_attrs unused_attrs in
      let i = Iarray.length view.columns in
      Run_popup.header_menu st tab view kind i used_attrs unused_attrs
        (if View.(table it) != st.playlist.table then None else
          Some (fun () -> st.geometry.playlist_shown <- false))
    )
  }) View.modify_view
*)


let subject_tracks' (module View : View) all =
  if all
  then all, " All", fun () -> View.(tracks it)
  else all, "", fun () -> View.(if is_same then selected else tracks) View.it

let subject_tracks (module View : View) =
  subject_tracks' (module View) (View.(Select.num_selected tab) = 0)

let subject_absent_tracks (module View : View) =
  subject_tracks' (module View) (not @@
    array_existsi (fun i (track : Data.track) ->
      View.(is_selected it i) && track.status = `Absent
    ) View.(tracks it)
  )

let tag_button (st : state) view =
  let all, _, get_tracks = subject_tracks view in
  tag st (get_tracks ()) (not all)

let list_menu (st : state) view cell_searches row_searches =
  let module View = (val view : View) in
  let geo = st.geometry in
  let sec = Option.get View.sec_opt in
  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
  let module CopyUi = SectionUi.Copy in

  let c = Ui.text_color geo.ui in
  let all, quant, get_tracks = subject_tracks view in
  Run_popup.command_menu st (Iarray.concat [
    [|
      `Entry (c, "Tag" ^ quant, Layout.KeyBind.tag, tag_avail st view),
        (fun () -> tag st (get_tracks ()) (not all));
      `Entry (c, "Rescan" ^ quant, Layout.KeyBind.rescan, rescan_avail st view),
        (fun () -> rescan st (get_tracks ()));
      `Separator, ignore;
      `Entry (c, "Copy", Layout.KeyBind.copy, copy_avail st view),
        (fun () -> copy st view);
      `Separator, ignore;
      `Entry (c, "Select All", Layout.KeyBind.all, select_all_avail st view),
        (fun () -> select_all st view);
      `Entry (c, "Select None", Layout.KeyBind.none, select_none_avail st view),
        (fun () -> select_none st view);
      `Entry (c, "Invert Selection", Layout.KeyBind.invert, select_invert_avail st view),
        (fun () -> select_invert st view);
      `Separator, ignore;
      `Entry (c, "Search...", Layout.KeyBind.search, search_avail st view),
        (fun () -> search st view);
    |];
    if cell_searches = [] || not (search_for_avail st view) then [||] else
    [|
       let s = String.concat " " (List.map (fun s -> "\"" ^ s ^ "\"") cell_searches) in
      `Entry (c, "Search for " ^ s, Layout.KeyBind.na, search_for_avail st view),
        (fun () -> search_for st view cell_searches)
    |];
    web_search_entries st row_searches;
    [|
      `Separator, ignore;
      `Entry (c, "Save as Playlist...", Layout.KeyBind.save, save_avail st view),
        (fun () -> save st view);
      `Entry (c, "Save Selection as Playlist...", Layout.KeyBind.na, save_sel_avail st view),
        (fun () -> save_sel st view);
      `Entry (c, "Save as Viewlist...", Layout.KeyBind.save2, save_view_avail st view),
        (fun () -> save_view st view);
      `Entry (c, "Queue" ^ quant ^ " to Playlist...", CopyUi.KeyBind.append_pl,
        queue_avail st view),
        (fun () -> queue st view false);
      `Entry (c, "Copy" ^ quant ^ " to Playlist...", CopyUi.KeyBind.replace_pl,
        queue_avail st view),
        (fun () -> queue st view true);
    |];
(*
    if View.modify_view = None then [||] else
    [|
      `Separator, ignore;
      `Entry (c, "Customise Columns...", Layout.KeyBind.na, true),
        (fun () -> header_menu st view);
    |];
*)
  ])

let edit_menu (st : state) view cell_searches row_searches pos_opt =
  let module View = (val view : View) in
  let geo = st.geometry in
  let sec = st.library.sections.(st.geometry.library_split - 1) in
  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
  let module CopyUi = SectionUi.Copy in

  let pos = Option.value pos_opt ~default: View.(length it) in
  let c = Ui.text_color geo.ui in
  let all, quant, get_tracks = subject_tracks view in
  let all_a, quant_a, _ = subject_absent_tracks view in
  let web_searches = web_search_entries st row_searches in
  Run_popup.command_menu st (Iarray.concat [
    [|
      `Entry (c, "Insert Separator", Layout.KeyBind.sep, separator_avail st view),
        (fun () -> separator st view pos);
      `Separator, ignore;
      `Entry (c, "Tag" ^ quant, Layout.KeyBind.tag, tag_avail st view),
        (fun () -> tag st (get_tracks ()) (not all));
      `Entry (c, "Rescan" ^ quant, Layout.KeyBind.rescan, rescan_avail st view),
        (fun () -> rescan st (get_tracks ()));
      `Entry (c, "Remove" ^ quant, Layout.KeyBind.del,
        if all then clear_avail st view else remove_avail st view),
        (fun () -> (if all then clear else remove) st view);
      `Entry (c, "Reverse" ^ quant, Layout.KeyBind.rev,
        if all then reverse_all_avail st view else reverse_avail st view),
        (fun () -> (if all then reverse_all else reverse) st view);
    |];
    if View.(table it) == st.playlist.table then [||] else
    [|
      `Entry (c, "Reorder as Sorted", Layout.KeyBind.reorder, reorder_avail st view),
        (fun () -> reorder st view);
    |];
    [|
      `Separator, ignore;
      `Entry (c, "Cut", Layout.KeyBind.cut, cut_avail st view),
        (fun () -> cut st view);
      `Entry (c, "Copy", Layout.KeyBind.copy, copy_avail st view),
        (fun () -> copy st view);
      `Entry (c, "Paste", Layout.KeyBind.paste, paste_avail st view),
        (fun () -> paste st view);
      `Entry (c, "Crop", Layout.KeyBind.crop, crop_avail st view),
        (fun () -> crop st view);
      `Separator, ignore;
      `Entry (c, "Select All", Layout.KeyBind.all, select_all_avail st view),
        (fun () -> select_all st view);
      `Entry (c, "Select None", Layout.KeyBind.none, select_none_avail st view),
        (fun () -> select_none st view);
      `Entry (c, "Invert Selection", Layout.KeyBind.invert, select_invert_avail st view),
        (fun () -> select_invert st view);
      `Separator, ignore;
      `Entry (c, "Wipe" ^ quant_a, Layout.KeyBind.wipe, wipe_avail all_a st view),
        (fun () -> wipe all_a st view);
      `Entry (c, "Repair" ^ quant_a ^ "...", Layout.KeyBind.repair_dir, repair_avail all_a st view),
        (fun () -> repair all_a st view);
      `Entry (c, "Dedupe" ^ quant, Layout.KeyBind.dedupe, dedupe_avail all st view),
        (fun () -> dedupe all st view);
      `Separator, ignore;
      `Entry (c, "Undo", Layout.KeyBind.undo, undo_avail st view),
        (fun () -> undo st view);
      `Entry (c, "Redo", Layout.KeyBind.redo, redo_avail st view),
        (fun () -> redo st view);
      `Separator, ignore;
    |];
    (if cell_searches = [] || not (search_for_avail st view) then [||] else
      let s = String.concat " " (List.map (fun s -> "\"" ^ s ^ "\"") cell_searches) in
      [|
        `Entry (c, "Search for " ^ s, Layout.KeyBind.na, search_for_avail st view),
          (fun () -> search_for st view cell_searches);
      |]
    );
    web_searches;
    (if cell_searches = [] && web_searches = [||] then [||] else
      [|
        `Separator, ignore;
      |]
    );
    [|
      `Entry (c, "Load...", Layout.KeyBind.load, load_avail st view),
        (fun () -> load st view);
      `Entry (c, "Save...", Layout.KeyBind.save, save_avail st view),
        (fun () -> save st view);
      `Entry (c, "Save Selection...", Layout.KeyBind.na, save_sel_avail st view),
        (fun () -> save_sel st view);
    |];
    if View.(table it) == st.playlist.table then [||] else
    [|
      `Entry (c, "Save View...", Layout.KeyBind.save2, save_view_avail st view),
        (fun () -> save_view st view);
      `Entry (c, "Queue" ^ quant ^ " to Playlist...", CopyUi.KeyBind.append_pl,
        queue_avail st view),
        (fun () -> queue st view false);
      `Entry (c, "Copy" ^ quant ^ " to Playlist...", CopyUi.KeyBind.replace_pl,
        queue_avail st view),
        (fun () -> queue st view true);
      `Entry (c, "Copy All from Playlist...", CopyUi.KeyBind.replace_lib,
        inherit_avail st view),
        (fun () -> inherit_ st view true);
    |];
    [|
      `Separator, ignore;
      `Entry (c, "Export" ^ quant ^ " Files...", Layout.KeyBind.export, export_avail st view),
        (fun () -> export false st view (get_tracks ()));
      `Entry (c, "Export" ^ quant ^ " Files with Position...", Layout.KeyBind.export, export_avail st view),
        (fun () -> export true st view (get_tracks ()));
    |];
(*
    if View.modify_view = None then [||] else
    [|
      `Separator, ignore;
      `Entry (c, "Customise Columns...", Layout.KeyBind.na, true),
        (fun () -> header_menu st view);
    |];
*)
    if View.(table it) != st.playlist.table then [||] else
    [|
      `Separator, ignore;
      let s = if geo.playlist_headers then "Hide" else "Show" in
      `Entry (c, s ^ " Column Headers", Layout.KeyBind.na, true),
        (fun () -> geo.playlist_headers <- not geo.playlist_headers);
    |];
  ])


(* Runner *)

let run_edit_panel (st : state) =
  let pl = st.playlist in
  let lib = st.library in
  let geo = st.geometry in

  let (module WindowUi) = Option.get st.layout in
  let module EditUi = WindowUi.Playlist.Edit in

  let sec_opt =
    if not (Geometry.library_shown geo) then None else
    List.find_opt (fun (sec : section) ->
      Option.exists (fun (dir : dir) ->
        dir.observer.(sec.index).views.tracks.shown <> None
      ) sec.current &&
      ( sec.tracks.focus || sec.albums.focus || sec.artists.focus ||
        sec.browser.focus || sec.search.focus )
    ) (Array.to_list (Array.sub lib.sections 0 geo.library_split))
  in
  let pl_focus = pl.table.focus in
  let lib_focus = sec_opt <> None in
  let focus = pl_focus || lib_focus in

  assert (not (pl_focus && lib_focus));
  assert (Geometry.playlist_shown geo || not pl_focus);
  assert (Geometry.library_shown geo || not lib_focus);

  let view =
    match sec_opt with
    | Some sec -> tracks_view st sec
    | None -> playlist_view st
  in
  let module View = (val view) in

  let active_if avail = if focus && avail st view then Some false else None in

  (* Separator button *)
  if EditUi.Button.sep focus (active_if separator_avail) then
  (
    (* Click on Separator button: insert separator *)
    let pos = Option.value View.(first_selected it) ~default: View.(length it) in
    separator st view pos
  );

  (* Edit buttons *)
  if EditUi.Button.del focus (active_if remove_avail)
  || EditUi.Key.del_alt (remove_avail st view) then
  (
    (* Click on Delete button: remove selected tracks from playlist *)
    remove st view
  );

  if EditUi.Button.crop focus (active_if crop_avail) then
  (
    (* Click on Crop button: remove unselected tracks from playlist *)
    crop st view
  );

  if EditUi.Button.wipe focus (active_if (wipe_avail true)) then
  (
    (* Click on Wipe button: remove invalid tracks *)
    let all, _, _ = subject_absent_tracks view in
    wipe all st view
  );

  if EditUi.Button.dedupe focus then
  (
    (* Dedupe key pressed or Shift-click on Wipe button: dedupe *)
    let all, _, _ = subject_absent_tracks view in
    dedupe all st view
  );

  if EditUi.Button.undo focus (active_if undo_avail) then
  (
    (* Click on Undo button: pop undo *)
    undo st view
  );

  if EditUi.Button.redo (focus && redo_avail st view) then
  (
    (* Redo key pressed or Shift-click on Undo button: pop redo *)
    redo st view
  );

  (* Edit keys *)
  if EditUi.Key.cut (focus && cut_avail st view) then
  (
    (* Press of Cut key: remove selected tracks and write them to clipboard *)
    cut st view
  );

  if EditUi.Key.copy ((focus || lib_focus) && copy_avail st view) then
  (
    (* Press of Copy key: write selected tracks to clipboard *)
    copy st view
  );

  if EditUi.Key.paste (focus && paste_avail st view) then
  (
    (* Press of Paste key: insert tracks from clipboard *)
    paste st view
  );

  if EditUi.Key.rev (focus && reverse_avail st view) then
  (
    (* Press of Reverse key with selection: reverse selection *)
    reverse st view
  )
  else if EditUi.Key.rev (focus && reverse_all_avail st view) then
  (
    (* Press of Reverse key without selection: reverse all *)
    reverse_all st view
  );

(*
  (* Tag button *)
  if EditUi.Button.tag focus (active_if tag_avail) then
  (
    (* Click on Tag button: execute tagging program *)
    let _, _, get_tracks = subject_tracks view in
    tag st (get_tracks ()) false;
  );

  if EditUi.Button.tag_add focus (focus && tag_avail st view) then
  (
    (* Shift-click on Tag button: execute tagging program, additively *)
    let _, _, get_tracks = subject_tracks view in
    tag st (get_tracks ()) true;
  );
*)

  (* Load button *)
  if EditUi.Button.load focus (active_if load_avail) then
  (
    (* Click on Load button: load playlist *)
    load st view
  );

  (* Save Playlist button *)
  if EditUi.Button.save focus (active_if save_avail)
  && Api.Key.are_modifiers_down [] then
  (
    (* Click on Save button: save playlist *)
    save st view
  );

  (* Save Viewlist button *)
  if EditUi.Button.view lib_focus then
  (
    (* Press of Save-View key or Shift-Click on Save button: save viewlist *)
    if save_view_avail st view then
      save_view st view
  );

  let (module SectionUi) = WindowUi.Library.sections.(geo.library_split - 1) in
  if SectionUi.Copy.shown then
  (
    let focus_copy = State.focus_noedit st in

    (* Append Library button *)
    if SectionUi.Copy.Button.append_lib focus_copy (active_if inherit_avail) then
    (
      (* (Double) Click on Inherit button: copy tracks from playlist *)
      inherit_ st view (Api.Mouse.is_double_click `Left)
    )
    else if SectionUi.Copy.Button.replace_lib (focus_copy && inherit_avail st view) then
    (
      (* Click on secondary Inherit button: replace tracks from playlist *)
      inherit_ st view true
    );

    (* Append Playlist button *)
    if SectionUi.Copy.Button.append_pl focus_copy (active_if queue_avail) then
    (
      (* (Double) Click on Queue button: copy tracks to playlist *)
      queue st view (Api.Mouse.is_double_click `Left)
    )
    else if SectionUi.Copy.Button.replace_pl (focus_copy && queue_avail st view) then
    (
      (* Click on secondary Queue button: replace tracks in playlist *)
      queue st view true
    );
  )
