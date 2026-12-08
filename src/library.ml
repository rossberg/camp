(* Library *)

open Audio_file
open Data

module IntSet = Set.Make(Int)
module Set = Set.Make(String)
module Map = Map.Make(String)


(* Helpers *)

let (.$()) = Iarray.get

(* HACK since OCaml 5.4 lacks Dynarray.to_iarray *)
let dynarray_to_iarray a = Obj.magic (Dynarray.to_array a)


(* Representations *)

type time = float

type display = [`Table | `Grid]

type ('data, 'attr) view =
{
  mutable shown : display option;
  mutable columns : 'attr columns;
  mutable sorting : 'attr sorting;
  mutable table : ('data, Cache.t) Table.t option;
}

type artists_view = (artist, artist_attr_ex) view
type albums_view = (album, album_attr_ex) view
type tracks_view = (track, track_attr_ex) view

type views =
{
  mutable custom : time;  (* most recent change; 0.0 = non-custom *)
  mutable folded : bool;
  mutable divider_width : int;
  mutable divider_height : int;
  artists : artists_view;
  albums : albums_view;
  tracks : tracks_view;
}

type dir = views array Data.dir

type cover =
  | NoCover
  | ScanCover
  | ScannedCover of Meta.picture
  | Cover of {image : Api.image; mutable last_use : int}

type section =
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

and scan =
{
  dir_queue : (bool * path * (unit -> bool)) Safe_queue.t;
  file_queue : (bool * path * (unit -> bool)) Safe_queue.t;
  cover_queue : (bool * path * (unit -> bool)) Safe_queue.t;
  dir_busy : string option Atomic.t;
  file_busy : string option Atomic.t;
  cover_busy : string option Atomic.t;
  completed : path option list Atomic.t;
  artists_refresh : (bool * (unit -> unit)) option Atomic.t array;
  albums_refresh : (bool * (unit -> unit)) option Atomic.t array;
  tracks_refresh : (bool * (unit -> unit)) option Atomic.t array;
  artists_busy : bool Atomic.t array;
  albums_busy : bool Atomic.t array;
  tracks_busy : bool Atomic.t array;
  changed : bool Atomic.t;
}

and t =
{
  mutable root : dir;
  mutable sections : section array;
  mutable log : Log.t option;
  mutable renaming : (section * int) option;
  rename : Edit.t;
  covers : cover Map.t Atomic.t;
  mutable covers_shown : bool;
  mutable age_covers : (path * cover) Seq.t;
  mutable views_clip : views option;
  mutable views_dir_default : views;
  mutable views_album_default : views;
  mutable views_playlist_default : views;
  scan : scan;
}


let max_sections = 3


(* Modals *)

let start_rename lib sec i = lib.renaming <- Some (sec, i)
let end_rename lib changed =
  lib.renaming <- None;
  if changed then Atomic.set lib.scan.changed true

let start_log lib log = lib.log <- Some log
let end_log lib = lib.log <- None


(* Validation *)

type error = string

let check msg b = if b then [] else [msg]
let check_opt opt f = Option.value (Option.map f opt) ~default: []

let ok lib =
  List.concat_map (fun i ->
    let sec = lib.sections.(i) in
    let s = string_of_int i in
    Table.ok ("browser " ^ s) sec.browser @
    Table.ok ("artists " ^ s) sec.artists @
    Table.ok ("albums " ^ s) sec.albums @
    Table.ok ("tracks " ^ s) sec.tracks @
    check "root folded" (not lib.root.view.(i).folded) @
    check "browser nonempty" (Table.length sec.browser > 0) @
    check "artists pos unset" (sec.artists.pos = None || sec.artists.pos = Some 0) @
    check "albums pos unset" (sec.albums.pos = None || sec.albums.pos = Some 0) @
    check "browser selection singular" (Table.num_selected sec.browser <= 1) @
    check "browser selection consistent with current"
      ( sec.current = None && Table.num_selected sec.browser = 0 ||
        Option.get sec.current == (Table.selected sec.browser).(0) ) @
    []
  ) (List.init max_sections Fun.id) @
  check_opt lib.log Log.ok @
  check "rename focus consistent" ((lib.renaming <> None) = lib.rename.focus) @
  []


(* Constructor *)

let artists_sorting = [`Artist, `Asc]
let artists_columns : artist_attr_ex columns =
[|
  `Artist, 150;
  `Albums, 20;
  `Tracks, 20;
|]

let albums_sorting = [`AlbumArtist, `Asc; `AlbumTitle, `Asc; `Codec, `Asc]
let albums_columns : album_attr_ex columns =
[|
  `Cover, 30;
  `Rating, 35;
  `AlbumArtist, 150;
  `AlbumTitle, 180;
  `Length, 30;
  `Tracks, 20;
  `Date, 60;
  `Country, 50;
  `Label, 50;
  `Codec, 30;
  `Rate, 50;
  `FileTime, 110;
  `FileSize, 50;
  `FilePath, 400;
|]

let tracks_sorting = [`Artist, `Asc; `Title, `Asc; `Codec, `Asc]
let tracks_columns : track_attr_ex columns =
[|
  `Cover, 30;
  `Rating, 35;
  `Artist, 150;
  `Title, 180;
  `Length, 30;
  `AlbumArtist, 100;
  `AlbumTitle, 150;
  `DiscTrack, 30;
  `Date, 60;
  `Country, 50;
  `Label, 50;
  `Codec, 30;
  `Rate, 50;
  `FileTime, 75;
  `FileSize, 50;
  `FilePath, 400;
|]

let album_sorting = [`DiscTrack, `Asc]
let album_columns : track_attr_ex columns =
  Iarray.append [|`DiscTrack, 30|]
    (Iarray.of_list
      (List.filter (fun (x, _) -> x <> `Track && x <> `DiscTrack)
        (Iarray.to_list tracks_columns)))

let playlist_sorting = [`Pos, `Asc]
let playlist_columns : track_attr_ex columns =
  Iarray.append [|`Pos, 30|] tracks_columns

let make_view shown columns sorting : _ view =
  { shown; columns; sorting; table = None }

let copy_view (view : _ view) =
  { view with shown = view.shown }

let artists_default_view = make_view None artists_columns artists_sorting
let albums_default_view = make_view None albums_columns albums_sorting
let tracks_default_view = make_view (Some `Table) tracks_columns tracks_sorting

let default_views =
  {
    custom = 0.0;
    folded = true;
    divider_width = 100;
    divider_height = 100;
    artists = make_view None [||] [];
    albums = make_view None [||] [];
    tracks = make_view (Some `Table) [||] [];
  }

let make_views_none () : views = default_views

let make_views () : views =
  { default_views with
    artists = copy_view artists_default_view;
    albums = copy_view albums_default_view;
    tracks = copy_view tracks_default_view;
  }

let root_default_views _ =
  { (make_views ()) with
    folded = false;
    artists = make_view (Some `Table) artists_columns artists_sorting;
    albums = make_view (Some `Table) albums_columns albums_sorting
  }

let dir_default_views = make_views ()

let album_default_views =
  { (make_views ()) with
    tracks = make_view (Some `Table) album_columns album_sorting
  }

let playlist_default_views =
  { (make_views ()) with
    tracks = make_view (Some `Table) playlist_columns playlist_sorting
  }

let touch_views (views : views) =
  views.custom <- Unix.gettimeofday ()

let clone_views (views : views) =
  {
    custom = 0.0;
    folded = true;
    divider_width = views.divider_width;
    divider_height = views.divider_height;
    artists = copy_view views.artists;
    albums = copy_view views.albums;
    tracks = copy_view views.tracks;
  }

let update_view (view : _ view) (from : _ view) =
  view.shown <- from.shown;
  view.columns <- from.columns;
  view.sorting <- from.sorting

let update_views (views : views) (from : views) =
  (* .folded and .custom are left untouched! *)
  views.divider_width <- from.divider_width;
  views.divider_height <- from.divider_height;
  update_view views.artists from.artists;
  update_view views.albums from.albums;
  update_view views.tracks from.tracks


let make_views_for' lib path : views =
  if path = "" then
    root_default_views ()
  else if is_playlist_path path || is_viewlist_path path then
    clone_views lib.views_playlist_default
(*
  else if is_album_path path then
    clone_views lib.views_album_default
*)
  else
    clone_views lib.views_dir_default

let make_views_for lib path : views array =
  Array.init max_sections (fun _ -> make_views_for' lib path)


let try_refresh name i action busy =
  match Atomic.exchange action None with
  | None -> false
  | Some (path, f) ->
    if !App.debug_refresh then
      Printf.eprintf "[refresh (%d) %s start]\n%!" i name;
    (try f () with exn ->
      Storage.log_exn "internal" exn ("refreshing " ^ name ^ " view"));
    Atomic.set busy false;  (* avoid race condition! *)
    if !App.debug_refresh then
      Printf.eprintf "[refresh (%d) %s complete]\n%!" i name;
    Option.iter (fun (keep_busy, _) ->
      if keep_busy then Atomic.set busy true;
      if !App.debug_refresh then
        Printf.eprintf "[refresh (%d) %s continued]\n%!" i name;
    ) (Atomic.get action);
    true

let try_refresh_sections name actions busies =
  let i = ref (-1) in
  Array.exists2 (fun a b ->incr i; try_refresh name !i a b) actions busies

let rec refresher scan () =
  if not (
    try_refresh_sections "tracks" scan.tracks_refresh scan.tracks_busy ||
    try_refresh_sections "albums" scan.albums_refresh scan.albums_busy ||
    try_refresh_sections "artists" scan.artists_refresh scan.artists_busy
  ) then
    Unix.sleepf 0.05;
  refresher scan ()

let rec atomic_update f a =
  let x = Atomic.get a in
  if not (Atomic.compare_and_set a x (f x)) then atomic_update f a

let rec scanner scan queue busy () =
  let local, path, f = Safe_queue.take queue in
  Atomic.set busy (Some path);
  let changed = f () in
  Atomic.set busy None;
  if changed then
    atomic_update (fun paths -> (if local then Some path else None)::paths)
      scan.completed;
  scanner scan queue busy ()

let make_scan () =
  let scan =
    {
      dir_queue = Safe_queue.create ();
      file_queue = Safe_queue.create ();
      cover_queue = Safe_queue.create ();
      dir_busy = Atomic.make None;
      file_busy = Atomic.make None;
      cover_busy = Atomic.make None;
      completed = Atomic.make [];
      artists_refresh = Array.init max_sections (fun _ -> Atomic.make None);
      albums_refresh = Array.init max_sections (fun _ -> Atomic.make None);
      tracks_refresh = Array.init max_sections (fun _ -> Atomic.make None);
      artists_busy = Array.init max_sections (fun _ -> Atomic.make false);
      albums_busy = Array.init max_sections (fun _ -> Atomic.make false);
      tracks_busy = Array.init max_sections (fun _ -> Atomic.make false);
      changed = Atomic.make false;
    }
  in
  ignore (Domain.spawn (scanner scan scan.dir_queue scan.dir_busy));
  ignore (Domain.spawn (scanner scan scan.file_queue scan.file_busy));
  ignore (Domain.spawn (scanner scan scan.cover_queue scan.cover_busy));
  ignore (Domain.spawn (refresher scan));
  scan

let save_db_fwd = ref ignore
let rec saver lib () =
  Unix.sleepf 30.0;
  !save_db_fwd lib;
  saver lib ()

let no_artists = Table.make 0
let no_albums = Table.make 0
let no_tracks = Table.make 0

let make_section library index =
  let sec =
    {
      library;
      index;
      current = None;
      error = "";
      error_time = 0.0;
      refresh_time = infinity;
      query = None;
      search = Edit.make 100;
      browser = Table.make 0;
      artists = no_artists;
      albums = no_albums;
      tracks = no_tracks;
    }
  in
  Table.set sec.browser [|library.root|];
  sec

let make () =
  let root_views = Array.init max_sections root_default_views in
  let root = Data.make_dir "" None (-1) root_views in
  root.name <- "All";
  let lib =
    {
      root;
      sections = [||];
      log = None;
      renaming = None;
      rename = Edit.make 100;
      covers_shown = true;
      covers = Atomic.make Map.empty;
      age_covers = Seq.empty;
      views_clip = None;
      views_dir_default = dir_default_views;
      views_album_default = album_default_views;
      views_playlist_default = playlist_default_views;
      scan = make_scan ();
    }
  in
  lib.sections <- Array.init max_sections (make_section lib);
  ignore (Domain.spawn (saver lib));
  lib


(* Error Messages *)

let error lib sec_opt msg =
  let sec = Option.value sec_opt ~default: lib.sections.(0) in
  sec.error <- msg;
  sec.error_time <- if msg = "" then infinity else Unix.gettimeofday ()


(* Attributes *)

let attr_prop = function
  | `Playlist -> "Playlist", `Left
  | `Pos -> "#   ", `Right
  | `FileExists -> "File Exists", `Left
  | `FilePath -> "File Path", `Left
  | `FileDir -> "File Location", `Left
  | `FileName -> "File Name", `Left
  | `FileExt -> "File Extension", `Left
  | `FileSize -> "File Size", `Right
  | `FileTime -> "File Date", `Left (* ? *)
  | `Codec -> "Format", `Left
  | `Channels -> "Channels", `Right
  | `Depth -> "Bit Depth", `Right
  | `SampleRate -> "Sample Rate", `Right
  | `BitRate -> "Bit Rate", `Right
  | `Rate -> "Rate", `Right
  | `Artist -> "Artist", `Left
  | `Title -> "Title", `Left
  | `Name -> "Artist - Title", `Left
  | `Length -> "Length", `Right
  | `Rating -> "Rating", `Left
  | `AlbumArtist -> "Album Artist", `Left
  | `AlbumTitle -> "Album Title", `Left
  | `AlbumName -> "Album Artist - Title", `Left
  | `Track -> "Track", `Right
  | `Tracks -> "Tracks", `Right
  | `Disc -> "Disc", `Right
  | `Discs -> "Discs", `Right
  | `DiscTrack -> "Track", `Right
  | `Albums -> "Albums", `Right
  | `Date -> "Date", `Left (* ? *)
  | `Year -> "Year", `Left (* ? *)
  | `Label -> "Label", `Left
  | `Country -> "Country", `Left
  | `Cover -> "Cover", `Center
  | `None -> assert false
  | `Custom (name, _, _) as attr ->
    name,
    match Query.any_attr_ex_type attr with
    | None | Some (BoolT | TextT | DateT (* ? *)) -> `Left
    | Some (IntT | TimeT) -> `Right

let attr_name attr = fst (attr_prop (attr :> any_attr_ex))
let attr_align attr = snd (attr_prop (attr :> any_attr_ex))


(* View Helpers *)

let current_is p sec =
  match sec.current with
  | None -> false
  | Some dir -> p dir

let current_is_all = current_is Data.is_all
let current_is_root = current_is Data.is_root
let current_is_dir = current_is Data.is_dir
let current_is_album = current_is Data.is_album
let current_is_playlist = current_is Data.is_playlist
let current_is_viewlist = current_is Data.is_viewlist

let current_is_shown_playlist sec =
  current_is (fun (dir : dir) ->
    dir.view.(sec.index).tracks.shown <> None && Data.is_playlist dir) sec

let current_is_shown_viewlist sec =
  current_is (fun (dir : dir) ->
    dir.view.(sec.index).tracks.shown <> None && Data.is_viewlist dir) sec

let current_is_plain_playlist sec =
  current_is (fun (dir : dir) ->
    sec.search.text = "" &&
    not (Table.has_selection sec.artists) &&
    not (Table.has_selection sec.albums) &&
    dir.view.(sec.index).tracks.shown <> None && Data.is_playlist dir
(*
    dir.view.tracks.sorting <> [] &&
    List.hd dir.view.tracks.sorting = (`Pos, `Asc)
*)
  ) sec


let artists_sorting sec (views : views array) = views.(sec.index).artists.sorting
let albums_sorting sec (views : views array) = views.(sec.index).albums.sorting
let tracks_sorting sec (views : views array) = views.(sec.index).tracks.sorting


(* Lookup *)

let rec find_dir lib path = find_dir' path lib.root
and find_dir' path (dir : dir) = Iarray.find_map (find_dir'' path) dir.children
and find_dir'' path (dir : dir) =
  if String.starts_with path ~prefix: dir.path then
    if String.length path = String.length dir.path then
      Some dir
    else
      find_dir' path dir
  else
    None

let find_entry_dir lib (dir : dir) =
  Array.find_index ((==) dir) lib.browser.entries

let find_parent lib (dir : dir) =
  match dir.parent with
  | None -> None
  | Some "" -> Some lib.root
  | Some path -> find_dir lib path

let rec find_parents lib dir =
  match find_parent lib dir with
  | None -> []
  | Some parent -> parent :: find_parents lib parent

let find_parent_pos lib (dir : dir) =
  let parent = Option.get (find_parent lib dir) in
  let siblings = parent.children in
  let rec loop i = if siblings.$(i) == dir then i else loop (i + 1) in
  loop 0

let rec find_track lib path = find_track' path lib.root
and find_track' path (dir : dir) =
  Iarray.find_map (find_track'' path) dir.children
and find_track'' path (dir : dir) =
  if String.starts_with path ~prefix: dir.path then
    if File.(dir path // "") = dir.path then
      Iarray.find_opt (fun (track : track) -> track.path = path) dir.tracks
    else
      find_track' path dir
  else
    None

let find_item lib (item : M3u.item) =
  match find_track lib item.path with
  | None -> Track.of_m3u_item item
  | Some track -> assert (track.pos = -1); track


let has_track lib (track : track) =
  find_track lib track.path <> None


(* Search, part 1 *)

let set_search' sec search =
  if search <> sec.search.text then Edit.set sec.search search;
  error sec.library (Some sec) "";
  sec.query <-
    match Query.parse_query sec.search.text with
    | Ok query -> Some query
    | Error msg ->
      error sec.library (Some sec) (msg ^ " in search query");
      Some Query.empty_query


(* Data Persistence *)

let library_name = "library.bin"
let browser_name = "browser.conf"
let browser_dir = "browser"
let view_ext = ".conf"

let save_db lib =
  if Atomic.exchange lib.scan.changed false then
  (
    Storage.save_string library_name (fun () ->
      Bin.encode Data.Encode.dir lib.root
    )
  )

let load_db lib =
  Storage.load_string library_name (fun s ->
    lib.root <- Bin.decode (Data.Decode.dir (make_views_for lib)) s;
  )

let _ = save_db_fwd := save_db


module Print =
struct
  open Text.Print

  let display_enum = ["table", `Table; "grid", `Grid]
  let display = enum display_enum

  let view attr =
    record (fun (x : _ view) -> [
      "shown", option display x.shown;
      "columns", Data.Print.columns attr x.columns;
      "sort", Data.Print.sorting attr x.sorting;
    ])

  let views full =
    record (fun (x : views) -> [
      "fold", bool x.folded;
      "custom", bool (x.custom <> 0.0);
    ] @ if not (x.custom <> 0.0 || full) then [] else [
      "div_w", int x.divider_width;
      "div_h", int x.divider_height;
      "artists", view Data.Print.artist_attr_ex x.artists;
      "albums", view Data.Print.album_attr_ex x.albums;
      "tracks", view Data.Print.track_attr_ex x.tracks;
    ])

  let dir (x : dir) =
    let views' = Array.copy x.view in
    Array.sort compare views';
    views false views'.(Array.length views' - 1)  (* save most recent *)
(*
    if max_sections = 1 then
      views false x.view.(0)
    else
      array (views false) x.view
*)

  let browsers (x : dir) =
    let rec tree i (dir : dir) =
      (dir.path, dir.view.(i).folded) ::
      List.concat_map (tree i) (Iarray.to_list dir.children)
    in
    if max_sections = 1 then
      map bool (tree 0 x)
    else
      array (map bool) (Array.init max_sections (fun i -> tree i x))
end

module Parse =
struct
  open Text.Parse

  let display = enum Print.display_enum

  let view attr : t -> _ view =
    record (fun r -> {
      shown = option display (r $ "shown");
      columns = Data.Parse.columns attr (r $ "columns");
      sorting = Data.Parse.sorting attr (r $ "sort");
      table = None;
    })

  let views : t -> views =
    record (fun r -> {
      custom = default 1.0
        (bool >-> fun b -> if b then 1.0 else 0.0) (r $? "custom");
      folded = bool (r $ "fold");
      divider_width = int (r $ "div_w");
      divider_height = int (r $ "div_h");
      artists = view Data.Parse.artist_attr_ex (r $ "artists");
      albums = view Data.Parse.album_attr_ex (r $ "albums");
      tracks = view Data.Parse.track_attr_ex (r $ "tracks");
    })

  let views_noncustom (views : views) =
    record (fun r ->
      apply (r $? "fold") bool (fun b -> views.folded <- b);
      apply (r $? "custom") bool
        (fun b -> views.custom <- if b then 1.0 else 0.0);
    )

  let dir u (dir : dir) =
(*
    let us = (array Fun.id ||| Array.make 1) u in
    Array.iteri (fun i ui ->
      if i < max_sections then
      (
*)
        let i = 0 in  (* only restore first view, init rest to non-custom *)
        let ui = u in
        views_noncustom dir.view.(i) ui;
        if dir.view.(i).custom <> 0.0 then
        (
          let view = dir.view.(i) in
          let view' = views ui in
          view'.artists.table <- view.artists.table;
          view'.albums.table <- view.albums.table;
          view'.tracks.table <- view.tracks.table;
          dir.view.(i) <- view';
        )
(*
      )
    ) us
*)

  let browsers u dir =
    let map = Array.map Map.of_list
      ((array (map bool) ||| (map bool >-> Array.make 1)) u) in
    let rec tree i map (dir : dir) =
      Option.iter (fun b ->
        if i < Array.length dir.view then dir.view.(i).folded <- b
      ) (Map.find_opt dir.path map);
      Iarray.iter (tree i map) dir.children
    in Array.iteri (fun i map -> tree i map dir) map
end

let sep_re = Str.(regexp (quote File.sep))
let colon_re = Str.regexp ":"
let percent_re = Str.regexp "%"

let dir_name dir =
  Storage.make_dir (Storage.path browser_dir);
  let file =
    if dir.path = "" then "%2f" else
    dir.path
      |> Str.global_replace percent_re "%%"
      |> Str.global_replace colon_re "%3a"
      |> Str.global_replace sep_re "%2f"
  in File.(browser_dir // file ^ view_ext)

let save_dir sec dir =
  let file = dir_name dir in
  let view = dir.view.(sec.index) in
  if view.custom <> 0.0 || not view.folded then
  (
    Storage.save_string file (fun () ->
      Text.print (Print.dir dir)
    )
  )
  else if Storage.exists file then
  (
    Storage.delete file;
  );
  if is_viewlist dir then File.save_safe `Bin dir.path dir.search

let rec load_dir lib (dir : dir) =
  let views = make_views_for lib dir.path in
  Array.iter2 (fun (new_views : views) (dir_views : views) ->
    new_views.artists.table <- dir_views.artists.table;
    new_views.albums.table <- dir_views.albums.table;
    new_views.tracks.table <- dir_views.tracks.table;
  ) views dir.view;
  dir.view <- views;
  Storage.load_string_opt (dir_name dir) (fun s ->
    try
      Parse.dir (Text.parse s) dir
    with Text.Syntax_error _ | Text.Type_error as exn ->
      Storage.log_exn "parse" exn ("while loading view state for " ^ dir.path)
  );
  if Array.exists (fun views -> views.custom = 0.0) dir.view then
  (
    Option.iter (fun parent ->
      load_dir lib parent;
      Array.iteri (fun i views ->
        if views.custom = 0.0 then
        (
          (* Secondary views inherit from primary, primary ones from parent *)
          let from = if i = 0 then parent else dir in
          update_views views from.view.(0)
        )
      ) dir.view;
    ) (find_parent lib dir);
    Array.iteri (fun i views ->
      if views.custom = 0.0 then
      (
        if (is_playlist dir || is_viewlist dir)
        && not (Iarray.exists (fun (x, _) -> x = `Pos) views.tracks.columns) then
        (
          views.tracks.columns <-
            Iarray.(append [|get playlist_columns 0|] views.tracks.columns);
          views.tracks.sorting <- playlist_sorting @ views.tracks.sorting;
          views.custom <- 0.5;
        )
        else if is_album dir && not (Iarray.exists
          (fun (x, _) -> x = `Track || x = `DiscTrack) views.tracks.columns) then
        (
          views.tracks.columns <-
            Iarray.(append [|get album_columns 0|] views.tracks.columns);
          views.tracks.sorting <- album_sorting @ views.tracks.sorting;
          views.custom <- 0.5;
        )
      )
    ) dir.view
  );
  if is_viewlist dir then
  (
    dir.search <- File.load `Bin dir.path;
    Array.iter (fun sec -> set_search' sec dir.search) lib.sections;
  )

let delete_dir _lib dir =
  Storage.delete (dir_name dir)


let save_browsers lib =
  Storage.save_string browser_name (fun () ->
    Text.print (Print.browsers lib.root)
  )

let load_browsers lib =
  Storage.load_string_opt browser_name (fun s ->
    try
      Parse.browsers (Text.parse s) lib.root
    with Text.Syntax_error _ | Text.Type_error as exn ->
      Storage.log_exn "parse" exn "while loading browser state"
  )


(* Covers *)

let rec update_cover lib f =
  let covers = Atomic.get lib.covers in
  let covers' = f covers in
  if not (Atomic.compare_and_set lib.covers covers covers') then
    update_cover lib f

let rec collect_covers lib win =
  let now = Api.Draw.frame win in
  let rec progress n =
    if n > 0 && Safe_queue.length lib.scan.cover_queue = 0 then
      match (*Unix.sleepf 0.02;*) Seq.uncons lib.age_covers with
      | None -> lib.age_covers <- Map.to_seq (Atomic.get lib.covers); true
      | Some ((path, cover), tail) ->
        lib.age_covers <- tail;
        (match cover with
        | Cover {last_use; _} when now - last_use > 3600 * 5 (* ~5 min *) ->
          update_cover lib (Map.remove path)
        | _ -> ()
        );
        progress (n - 1)
    else false
  in
(*
  let completed = progress 20 in
  collect_covers_cont lib win (if completed then 0.02 else 0.0);
*)
  let completed = progress 100 in
  let delay = if completed then 10.0 else 0.1 in
  ignore (Domain.spawn (fun () -> collect_covers_cont lib win delay));
  false

and collect_covers_cont lib win delay =
  Unix.sleepf delay;
  Safe_queue.add (false, "(collect)", fun () -> collect_covers lib win) lib.scan.cover_queue

let rescan_cover' lib path =
  try
    let cover =
      try
        let meta = Meta.load path in
        match meta.cover with
        | None -> NoCover
        | Some pic -> ScannedCover pic
      with Sys_error _ -> NoCover
    in
    update_cover lib (Map.add path cover);
    (*Unix.sleepf 0.001;  (* avoid too much load *)*)
    false
  with exn ->
    Storage.log_exn "file" exn ("scanning cover " ^ path);
    false

let rescan_cover lib path =
  update_cover lib (Map.add path ScanCover);
  Safe_queue.add (false, path, fun () -> rescan_cover' lib path)
    lib.scan.cover_queue

let load_cover lib win path =
  if M3u.is_separator path then None else
  match Map.find_opt path (Atomic.get lib.covers) with
  | Some NoCover when Api.Draw.frame win mod 300 = 13 ->
    rescan_cover lib path; None  (* retry after about 5s *)
  | Some (NoCover | ScanCover) -> None
  | Some (Cover cover) -> cover.last_use <- Api.Draw.frame win; Some cover.image
  | Some (ScannedCover pic) ->
    let cover, result =
      match Api.Image.load_from_memory win pic.mime pic.data with
      | exception _ -> NoCover, None
      | image -> Cover {image; last_use = Api.Draw.frame win}, Some image
    in update_cover lib (Map.add path cover); result
  | None ->
    (* Start collector job if this is the first cover loaded. *)
    if Map.is_empty (Atomic.get lib.covers) then
      collect_covers_cont lib win 0.0;
    rescan_cover lib path; None

let purge_covers lib =
  Atomic.set lib.covers Map.empty;
  lib.age_covers <- Seq.empty

let activate_covers lib b =
  lib.covers_shown <- b;
  if not b then purge_covers lib


(* Scanning *)

type scan_mode = [`Quick | `Thorough]

let is_very_quick = function
  | `VeryQuick -> true
  | _ -> false

let rescan_track' lib _sec_opt mode (track : track) =
  let file = {track.file with time = track.file.time} in
  let old = {track with file; memo = None} in
  try
    if not (File.exists track.path) then
    (
      track.status <- `Absent;
    )
    else if File.is_dir track.path then
    (
      track.status <- `Invalid;
    )
    else if not (Data.is_track_path track.path) then
    (
      let stats = File.stat track.path in
      track.file.size <- stats.st_size;
      track.file.time <- stats.st_mtime;
      track.status <- `Invalid;
    )
    else
    (
      let stats = File.stat track.path in
      track.file.size <- stats.st_size;
      track.file.time <- stats.st_mtime;
      if
        mode = `Thorough || track.status = `Undet ||
        track.file.size <> old.file.size || track.file.time <> old.file.time
      then
      (
        let meta = Meta.load track.path in
        track.format <- Some (Format.read track.path);
        track.meta <- Some {meta with cover = None};
        track.status <- `Det;
        Option.iter (fun cover ->
          update_cover lib (Map.add track.path (ScannedCover cover))
        ) meta.cover;
      )
      else if track.status = `Absent then
      (
        track.status <- `Undet;
        update_cover lib (Map.remove track.path);
      )
    );
    let time = Unix.gettimeofday () in
    let memo = track.memo in
    track.memo <- None;
    track.file.age <- time;
    old.file.age <- time;
    let changed = track <> old in
    if changed then
    (
      (* For playlist tracks, update possible copy in library *)
      if track.playlist <> "" then
      (
        Option.iter (fun track' ->
          track'.format <- track.format;
          track'.meta <- track.meta;
          track'.status <- track.status;
          track'.memo <- track.memo;
        ) (find_track lib track.path)
      );
      Atomic.set lib.scan.changed true;
    )
    else
    (
      track.memo <- memo;
    );
    changed
  with exn ->
    Storage.log_exn "file" exn ("scanning track " ^ track.path);
    false

let rescan_dir_tracks' lib sec_opt mode (dir : dir) =
  if !App.debug_scan then
    Printf.eprintf "[scan_dir_tracks started] %s\n%!" dir.path;
  try
    let new_tracks = Dynarray.create () in
    let old_tracks =
      Iarray.fold_left (fun map (track : track) ->
        Map.add track.path track map
      ) Map.empty dir.tracks
    in
    let updates = ref 0 in
    Array.iter (fun file ->
      let dir_path = dir.path in
      let path = File.(dir_path // file) in
      if not (File.is_dir path) && Data.is_track_path path then
      (
        let track =
          match Map.find_opt path old_tracks with
          | Some track -> track
          | None -> Data.make_track path
        in
        Dynarray.add_last new_tracks track;
        if rescan_track' lib sec_opt mode track then incr updates
      )
    ) (File.read_dir dir.path);
    dir.tracks <- dynarray_to_iarray new_tracks;
    let changed =
      !updates > 0 || Iarray.length dir.tracks <> Map.cardinal old_tracks in
    if changed then Atomic.set lib.scan.changed true;
    if !App.debug_scan then
      Printf.eprintf "[scan_dir_tracks done] %s\n%!" dir.path;
    changed
  with exn ->
    if !App.debug_scan then
      Printf.eprintf "[scan_dir_tracks failed] %s\n%!" dir.path;
    Storage.log_exn "file" exn ("scanning tracks in directory " ^ dir.path);
    true

let rescan_playlist' lib _sec_opt _mode (dir : dir) =
  if !App.debug_scan then
    Printf.eprintf "[scan_playlist start] %s\n%!" dir.path;
  try
    let items = Iarray.of_list (M3u.load M3u.Native dir.path) in
    dir.tracks <-
      Iarray.mapi (fun pos item ->
        {(find_item lib item) with pos; playlist = dir.path}
      ) items;
    if !App.debug_scan then
      Printf.eprintf "[scan_playlist done] %s\n%!" dir.path;
    true
  with exn ->
    if !App.debug_scan then
      Printf.eprintf "[scan_playlist failed] %s\n%!" dir.path;
    (match exn with
    | Sys_error _ -> ()
    | _ -> Storage.log_exn "file" exn ("scanning playlist " ^ dir.path);
    );
    true

let rescan_viewlist' lib sec_opt _mode (dir : dir) =
  if !App.debug_scan then
    Printf.eprintf "[scan_viewlist start] %s\n%!" dir.path;
  try
    let s = File.load `Bin dir.path in
    (match Query.parse_query s with
    | Error msg ->
      dir.error <- msg ^ " in viewlist query " ^ dir.path;
      dir.tracks <- [||];
      error lib sec_opt dir.error;
    | Ok query ->
      let filter (track : track) = false, false, (track.pos = -1) in
      let _, _, tracks = Query.exec query filter lib.root in
      dir.error <- "";
      dir.tracks <-
        Iarray.init (Array.length tracks) (fun i ->
          {tracks.(i) with pos = i; playlist = dir.path}
        );
    );
    if !App.debug_scan then
      Printf.eprintf "[scan_viewlist done] %s\n%!" dir.path;
    true
  with exn ->
    if !App.debug_scan then
      Printf.eprintf "[scan_viewlist failed] %s\n%!" dir.path;
    (match exn with
    | Sys_error _ -> ()
    | _ -> Storage.log_exn "file" exn ("scanning viewlist " ^ dir.path);
    );
    true


let rec rescan_dir' lib sec_opt mode (origin : dir) =
  if !App.debug_scan then
    Printf.eprintf "[scan_dir start] %s\n%!" origin.path;
  let rec scan_file (parent : dir) old_dirs file =
    let parent_path = parent.path in
    let path = File.(parent_path // file) in
    let subdir path' change_if_new =
      match Map.find_opt path' old_dirs with
      | Some dir -> dir
      | None ->
        if change_if_new then Atomic.set lib.scan.changed true;
        Data.make_dir path' (Some parent_path) (parent.nest + 1)
          (make_views_for lib path')
    in
    if File.is_dir path then
      let dir = subdir File.(path // "") false in
      if is_very_quick mode then
        if dir.children = [||] && dir.tracks = [||] then None else Some [dir]
      else
        scan_dir dir
    else if Data.is_playlist_path path then
      scan_playlist (subdir path true)
    else if Data.is_viewlist_path path then
      scan_viewlist (subdir path true)
    else if Data.is_track_path path then
      Some []  (* deferred to directory scan *)
    else
      None

  and scan_dir (dir : dir) =
    Domain.cpu_relax ();
    let old_dirs =
      Iarray.fold_left (fun map (dir : dir) ->
        Map.add dir.path dir map
      ) Map.empty dir.children
    in
    let files = File.read_dir dir.path in
    Array.sort compare files;
    match
      let dirs_of = Option.value ~default: [] in
      Array.fold_left (fun r file ->
        match r, scan_file dir old_dirs file with
        | None, None -> None
        | dirs1, dirs2 -> Some (dirs_of dirs1 @ dirs_of dirs2)
      ) None files
    with
    | None ->
      if dir.children <> [||] then Atomic.set lib.scan.changed true;
      None
    | Some dirs ->
      if Data.is_track_path dir.name then
      (
        Atomic.set lib.scan.changed true;
        dir.name <- File.remove_extension dir.name;
      );
      let children' = Array.of_list dirs in
      Array.stable_sort Data.compare_dir children';
      (* Post-process to preserve possible custom order among old dirs. *)
      let new_dirs =
        Array.fold_left (fun (i, map) (dir : dir) ->
          i + 1, Map.add dir.path i map
        ) (0, Map.empty) children' |> snd |> ref
      in
      let i = ref 0 in
      let j = ref 0 in
      let changed = ref (Array.length children' <> Iarray.length dir.children) in
      while !i < Iarray.length dir.children do
        let dir = dir.children.$(!i) in
        match Map.find_opt dir.path !new_dirs with
        | None -> absent_dir dir; changed := true; incr i  (* removed dir *)
        | Some k when k = !j -> incr i; incr j  (* unchanged dir *)
        | Some k when Map.mem children'.(!j).path old_dirs ->
          (* Manually reordered dir; pull forward *)
          assert (k > !j);
          let pull = children'.(k) in
          for p = k - 1 downto !j do
            children'.(p + 1) <- children'.(p);
            new_dirs := Map.add children'.(p).path (p + 1) !new_dirs
          done;
          children'.(!j) <- pull;
          incr i; incr j
        | Some _ -> changed := true; incr j  (* added dir *)
      done;
      if !changed then Atomic.set lib.scan.changed true;
      dir.children <- Iarray.of_array children';
      rescan_dir_tracks lib sec_opt mode dir;
      Some [dir]

  and scan_playlist (dir : dir) =
    if is_playlist_path dir.name then dir.name <- File.remove_extension dir.name;
    if not (is_very_quick mode) then rescan_playlist lib sec_opt mode dir;
    Some [dir]

  and scan_viewlist (dir : dir) =
    if is_viewlist_path dir.name then dir.name <- File.remove_extension dir.name;
    if not (is_very_quick mode) then rescan_viewlist lib sec_opt mode dir;
    Some [dir]

  and absent_dir (dir : dir) =
    Data.iter_dir (fun (dir : dir) ->
      if Data.is_dir dir then
        Iarray.iter (fun (track : track) -> track.status <- `Absent) dir.tracks
    ) dir
  in

  try
    if File.exists_dir origin.path then
      ignore (scan_dir origin)
    else
      absent_dir origin;
    if !App.debug_scan then
      Printf.eprintf "[scan_dir done] %s\n%!" origin.path;
    true
  with exn ->
    if !App.debug_scan then
      Printf.eprintf "[scan_dir failed] %s\n%!" origin.path;
    Storage.log_exn "file" exn ("scanning directory " ^ origin.path);
    true


and rescan_playlist lib sec_opt mode (dir : dir) =
  if !App.debug_scan then
    Printf.eprintf "[scan_playlist scheduled] %s\n%!" dir.path;
  Safe_queue.add (true, dir.path, fun () -> rescan_playlist' lib sec_opt mode dir)
    lib.scan.file_queue

and rescan_viewlist lib sec_opt mode (dir : dir) =
  if !App.debug_scan then
    Printf.eprintf "[scan_viewlist scheduled] %s\n%!" dir.path;
  Safe_queue.add (true, dir.path, fun () -> rescan_viewlist' lib sec_opt mode dir)
    lib.scan.file_queue

and rescan_track lib sec_opt mode (track : track) =
  if !App.debug_scan then
    Printf.eprintf "[scan_track scheduled] %s\n%!" track.path;
  Safe_queue.add (true, track.path, fun () -> rescan_track' lib sec_opt mode track)
    lib.scan.file_queue

and rescan_dir_tracks lib sec_opt mode (dir : dir) =
  if !App.debug_scan then
    Printf.eprintf "[scan_dir_tracks scheduled] %s\n%!" dir.path;
  Safe_queue.add (true, dir.path, fun () -> rescan_dir_tracks' lib sec_opt mode dir)
    lib.scan.dir_queue

and rescan_dir lib sec_opt mode (dir : dir) =
  if Data.is_playlist dir then
    rescan_playlist lib sec_opt `Thorough dir
  else if Data.is_viewlist dir then
    rescan_viewlist lib sec_opt `Thorough dir
  else
  (
    if !App.debug_scan then
      Printf.eprintf "[scan_dir scheduled] %s\n%!" dir.path;
    Safe_queue.add
      ( false,
        dir.path,
        fun () -> rescan_dir' lib sec_opt (mode :> [scan_mode | `VeryQuick]) dir
      ) lib.scan.dir_queue
  )


let rescan_dirs lib mode dirs = Array.iter (rescan_dir lib None mode) dirs
let rescan_root lib mode = rescan_dirs lib mode (Iarray.to_array lib.root.children)
let rescan_tracks lib mode tracks = Array.iter (rescan_track lib None mode) tracks

let rescan_done lib = Atomic.exchange lib.scan.completed []
let rescan_busy lib =
  match Atomic.get lib.scan.dir_busy with
  | None -> Atomic.get lib.scan.file_busy
  | some -> some


(* Browser *)

let length_browser sec = Table.length sec.browser

let defocus_section sec =
  Table.defocus sec.browser;
  Table.defocus sec.artists;
  Table.defocus sec.albums;
  Table.defocus sec.tracks;
  Edit.defocus sec.search

let defocus lib =
  Array.iter defocus_section lib.sections

let focus_browser sec =
  defocus sec.library;
  Table.focus sec.browser

let focus_search sec =
  defocus sec.library;
  Edit.focus sec.search


let selected_dir sec =
  Table.first_selected sec.browser

let forget_dir sec =
  Option.iter (fun (dir : dir) ->
    let forget_view view =
      Option.iter (fun tab ->
        Table.defocus tab;
        Table.uncache tab;
        (* Avoid keeping table around redundantly *)
        if Table.is_untouched tab then view.table <- None;
      ) view.table
    in
    let views = dir.view.(sec.index) in
    forget_view views.artists;
    forget_view views.albums;
    forget_view views.tracks;
  ) sec.current

let deselect_dir sec =
  Table.deselect_all sec.browser;
  forget_dir sec;
  sec.current <- None;
  sec.artists <- no_artists;
  sec.albums <- no_albums;
  sec.tracks <- no_tracks

let select_dir sec i =
  let dir = sec.browser.entries.(i) in
  if sec.current <> Some dir then
  (
    let remember_view view n =
      if view.table = None then view.table <- Some (Table.make n);
      Option.get view.table
    in
    Table.deselect_all sec.browser;
    Table.select sec.browser i i;
    forget_dir sec;
    sec.current <- Some dir;
    sec.artists <- remember_view dir.view.(sec.index).artists 0;
    sec.albums <- remember_view dir.view.(sec.index).albums 0;
    sec.tracks <- remember_view dir.view.(sec.index).tracks 100;
    load_dir sec.library dir;
    if Data.is_playlist dir then
      rescan_playlist sec.library (Some sec) `Thorough dir
    else if Data.is_viewlist dir then
      rescan_viewlist sec.library (Some sec) `Thorough dir
  )


let refresh_browser sec =
  if !App.debug_refresh then
    Printf.eprintf "[refresh (%d) browser start]\n%!" sec.index;
  let current = sec.current in
  sec.current <- None;
  let rec entries (dir : dir) acc =
    Option.iter (fun (cur : dir) ->
      if cur.path = dir.path then sec.current <- Some dir) current;
    dir :: (
      if dir.view.(sec.index).folded
      then acc
      else Iarray.fold_right entries dir.children acc
    )
  in
  let selection = Table.save_selection sec.browser in
  Table.set sec.browser (Array.of_list (entries sec.library.root []));
  Table.restore_selection sec.browser (fun dir -> dir.path) (module Set)
    selection;
  if !App.debug_refresh then
    Printf.eprintf "[refresh (%d) browser complete]\n%!" sec.index

let refresh_all_browsers lib =
  Array.iter refresh_browser lib.sections


let insert_dir sec path =
  match find_dir sec.library File.(dir path // "") with
  | None ->
    error sec.library (Some sec) "Cannot find directory in library";
    None
  | Some parent ->
    ignore (rescan_dir' sec.library (Some sec) `VeryQuick parent);
    refresh_all_browsers sec.library;
    Iarray.find_opt (fun (dir : dir) -> dir.path = path) parent.children

let remove_dir sec path =
  match find_dir sec.library File.(dir path // "") with
  | None ->
    error sec.library (Some sec) "Cannot find directory in library anymore";
    false
  | Some parent ->
    ignore (rescan_dir' sec.library (Some sec) `VeryQuick parent);
    refresh_all_browsers sec.library;
    not (Iarray.exists (fun (dir : dir) -> dir.path = path) parent.children)

let move_dir sec dir pos pos' =
  if pos <> pos' then
  (
    let children = dir.children in
    assert (pos < Iarray.length children);
    assert (pos' < Iarray.length children);
    let lo, hi = min pos pos', max pos pos' in
    dir.children <-  (* atomic update! *)
      Iarray.init (Iarray.length children) (fun i ->
        if i < lo || i > hi then
          children.$(i)
        else if i = pos' then
          children.$(pos)
        else if pos < pos' then
          children.$(i + 1)
        else
          children.$(i - 1)
      );
    Atomic.set sec.library.scan.changed true;
    refresh_all_browsers sec.library;
  )

let reverse_dir sec dir =
  let n = Iarray.length dir.children in
  dir.children <- Iarray.init n (fun i -> dir.children.$(n - i - 1));
  save_dir sec dir;
  refresh_all_browsers sec.library

let rec has_playlist_dir dir =
  Data.is_playlist dir || Data.is_viewlist dir ||
  Iarray.exists has_playlist_dir dir.children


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

let rotate_sections lib i n d =
  array_rotate lib.sections i n d;
  Array.iteri (fun i (sec : section) -> sec.index <- i) lib.sections;
  array_rotate lib.scan.artists_refresh i n d;
  array_rotate lib.scan.albums_refresh i n d;
  array_rotate lib.scan.tracks_refresh i n d;
  array_rotate lib.scan.artists_busy i n d;
  array_rotate lib.scan.albums_busy i n d;
  array_rotate lib.scan.tracks_busy i n d;

  (* Rotate visible directory views, avoiding aliased ones *)
  let dirs = ref [] in
  Array.iter (fun (sec : section) ->
    Option.iter (fun (dir : dir) ->
      if not (List.memq dir !dirs) then
      (
        dirs := dir :: !dirs;
        array_rotate dir.view i n d;
      )
    ) sec.current;
  ) lib.sections



(* Views *)

let focus_artists sec =
  defocus sec.library;
  Table.focus sec.artists

let focus_albums sec =
  defocus sec.library;
  Table.focus sec.albums

let focus_tracks sec =
  defocus sec.library;
  Table.focus sec.tracks


let has_selection sec = Table.has_selection sec.tracks
let num_selected sec = Table.num_selected sec.tracks
let first_selected sec = Table.first_selected sec.tracks
let last_selected sec = Table.last_selected sec.tracks
let is_selected sec i = Table.is_selected sec.tracks i
let selected sec = Table.selected sec.tracks

let select_all sec = Table.select_all sec.tracks
let deselect_all sec = Table.deselect_all sec.tracks
let select_invert sec = Table.select_invert sec.tracks
let select sec i j = Table.select sec.tracks i j
let deselect sec i j = Table.deselect sec.tracks i j

let dirty_all lib =
  Array.iter (fun sec ->
    Table.dirty sec.browser;
    Table.dirty sec.artists;
    Table.dirty sec.albums;
    Table.dirty sec.tracks;
  ) lib.sections

let refresh_delay = 2.0

let filter_artist selected =
  let artists =
    Array.fold_left (fun s (artist : artist) -> Set.add artist.name s)
      Set.empty selected
  in fun (track : track) ->
    artists = Set.empty ||
    let artist = Data.track_attr_string track `Artist in
    Set.mem artist artists ||
    let albumartist = Data.track_attr_string track `AlbumArtist in
    Set.mem albumartist artists ||
    List.exists (fun n -> Set.mem n artists) (Meta.artists_of_artist artist) ||
    List.exists (fun n -> Set.mem n artists) (Meta.artists_of_artist albumartist)

let filter_album selected =
  let albums =
    Array.fold_left (fun s (album : album) ->
      Query.AlbumSet.add (Query.album_key album) s
    ) Query.AlbumSet.empty selected
  in fun (track : track) ->
    albums = Query.AlbumSet.empty ||
    Query.AlbumSet.mem (Query.track_album_key track) albums

let selections sec =
  Table.(selected sec.artists, selected sec.albums, selected sec.tracks)

let filter with_artists with_albums with_tracks with_seps selections =
  let sel_artists, sel_albums, _ = selections in
  let filter_artist = filter_artist sel_artists in
  let filter_album = filter_album sel_albums in
  fun (track : track) ->
    let is_sep = is_separator track in
    let has_artist = filter_artist track in
    let has_album = filter_album track in
    with_artists && not is_sep,
    with_albums && has_artist && not is_sep,
    with_tracks && has_artist && has_album && (not is_sep || with_seps)

let sort attr_string sorting entries =
  if sorting <> [] then
  Storage.log_time "sort" (fun () ->
    let entries' =
      Array.map (fun entry -> Data.key_entry attr_string sorting entry, entry)
        entries
    in
    Array.stable_sort compare entries';
    Array.iteri (fun i (_, entry) -> entries.(i) <- entry) entries';
  )

let refresh_view sec (tab : _ Table.t) selection attr_string sorting key set f =
  match sec.current with
  | None -> Table.remove_all tab
  | Some dir ->
    let query =
      if dir.error <> "" then
        (error sec.library (Some sec) dir.error; Query.empty_query)
      else
        Option.value sec.query ~default: Query.full_query
    in
    let entries = f dir query (is_playlist dir) in
    sort attr_string (sorting dir.view) entries;
    Mutex.protect tab.mutex (fun () ->
      Table.set tab entries;
      Table.restore_selection tab key set selection;
    )

let refresh_tracks_view sec (_, _, sel) f =
  refresh_view sec sec.tracks sel
    Query.track_attr_ex_string (tracks_sorting sec) Query.track_key
    (module Query.TrackSet) f
let refresh_albums_view sec (_, sel, _) f =
  refresh_view sec sec.albums sel
    Query.album_attr_ex_string (albums_sorting sec) Query.album_key
    (module Query.AlbumSet) f
let refresh_artists_view sec (sel, _, _) f =
  refresh_view sec sec.artists sel
    Query.artist_attr_ex_string (artists_sorting sec) Query.artist_key
    (module Query.ArtistSet) f

let refresh_tracks_sync' sec selections =
  refresh_tracks_view sec selections
    (fun dir query with_seps ->
      let fil = filter false false true with_seps selections in
      let _, _, tracks = Query.exec query fil dir in
      tracks
    )

let refresh_albums_tracks_sync' sec selections =
  refresh_tracks_view sec selections
    (fun dir query with_seps ->
      let fil = filter false true true with_seps selections in
      let _, albums, tracks = Query.exec query fil dir in
      refresh_albums_view sec selections (fun _dir _query _with_seps -> albums);
      tracks
    )

let refresh_artists_albums_sync' sec selections =
  refresh_albums_view sec selections
    (fun dir query with_seps ->
      let fil = filter true true false with_seps selections in
      let artists, albums, _ = Query.exec query fil dir in
      refresh_artists_view sec selections (fun _dir _query _with_seps -> artists);
      albums
    )

let refresh_artists_albums_tracks_sync' sec selections =
  sec.refresh_time <- infinity;
  refresh_tracks_view sec selections
    (fun dir query with_seps ->
      let fil = filter true true true with_seps selections in
      let artists, albums, tracks = Query.exec query fil dir in
      refresh_artists_view sec selections (fun _dir _query _with_seps -> artists);
      refresh_albums_view sec selections (fun _dir _query _with_seps -> albums);
      tracks
    )

let refresh_tracks_sync sec =
  refresh_tracks_sync' sec (selections sec)
let refresh_albums_tracks_sync sec =
  refresh_albums_tracks_sync' sec (selections sec)
let refresh_artists_albums_sync sec =
  refresh_artists_albums_sync' sec (selections sec)
let refresh_artists_albums_tracks_sync sec =
  refresh_artists_albums_tracks_sync' sec (selections sec)

let refresh_tracks ?(busy = true) ?(after = ignore) sec =
  let selections = lazy (selections sec) in
  let vscroll_tracks = sec.tracks.vscroll in
  if busy then
  (
    if !App.debug_refresh then
      Printf.eprintf "[refresh (%d) tracks queued]\n%!" sec.index;
    Atomic.set sec.library.scan.tracks_busy.(sec.index) true;
    ignore (Lazy.force selections);
    Table.set sec.tracks [||];
  );
  Atomic.set sec.library.scan.tracks_refresh.(sec.index)
    (Some (busy, fun () ->
      refresh_tracks_sync' sec (Lazy.force selections);
      Table.set_vscroll sec.tracks vscroll_tracks 1 4;
      after ();
    ))

let refresh_albums_tracks ?(busy = true) ?(after = ignore) sec =
  let selections = lazy (selections sec) in
  let vscroll_tracks = sec.tracks.vscroll in
  let vscroll_albums = sec.albums.vscroll in
  if busy then
  (
    if !App.debug_refresh then
      Printf.eprintf "[refresh (%d) albums queued]\n%!" sec.index;
    Atomic.set sec.library.scan.albums_busy.(sec.index) true;
    ignore (Lazy.force selections);
    Table.set sec.tracks [||];
    Table.set sec.albums [||];
  );
  Atomic.set sec.library.scan.albums_refresh.(sec.index)
    (Some (busy, fun () ->
      refresh_albums_tracks_sync' sec (Lazy.force selections);
      Table.set_vscroll sec.tracks vscroll_tracks 1 4;
      Table.set_vscroll sec.albums vscroll_albums 1 4;
      after ();
    ))

let refresh_artists_albums_tracks ?(busy = true) ?(after = ignore) sec =
  let selections = lazy (selections sec) in
  let vscroll_tracks = sec.tracks.vscroll in
  let vscroll_albums = sec.albums.vscroll in
  let vscroll_artists = sec.artists.vscroll in
  if busy && sec.artists.entries = [||] then
  (
    if !App.debug_refresh then
      Printf.eprintf "[refresh (%d) artists queued]\n%!" sec.index;
    Atomic.set sec.library.scan.artists_busy.(sec.index) true;
    ignore (Lazy.force selections);
    Table.set sec.tracks [||];
    Table.set sec.albums [||];
    Table.set sec.artists [||];
  );
  Atomic.set sec.library.scan.artists_refresh.(sec.index)
    (Some (busy, fun () ->
      refresh_artists_albums_tracks_sync' sec (Lazy.force selections);
      Table.set_vscroll sec.tracks vscroll_tracks 1 4;
      Table.set_vscroll sec.albums vscroll_albums 1 4;
      Table.set_vscroll sec.artists vscroll_artists 1 4;
      after ();
    ))

let refresh_artists_is_busy sec =
  Atomic.get sec.library.scan.artists_busy.(sec.index)

let refresh_albums_is_busy sec =
  Atomic.get sec.library.scan.albums_busy.(sec.index) ||
  refresh_artists_is_busy sec

let refresh_tracks_is_busy sec =
  Atomic.get sec.library.scan.tracks_busy.(sec.index) ||
  refresh_albums_is_busy sec

let refresh_all lib =
  refresh_all_browsers lib;
  Array.iter refresh_artists_albums_tracks lib.sections


(*
let rescan_affects_views lib path_opts =
  match lib.current with
  | None -> false
  | Some dir ->
    List.exists (function
      | None -> true
      | Some path ->
        String.starts_with ~prefix: dir.path path ||
        not (Data.is_dir dir) &&
        Array.exists (fun track ->
          String.starts_with ~prefix: path track.path) lib.tracks.entries
    ) path_opts

let refresh_after_rescan lib =
  let updated = rescan_done lib in
  if List.mem None updated then
  (
    refresh_all_browsers lib;
    refresh_artists_albums_tracks lib ~busy: false;
  )
  else if rescan_affects_views lib updated then
    refresh_artists_albums_tracks lib ~busy: false
*)

let refresh_after_rescan lib =
  let updates = rescan_done lib in
  let now = Unix.gettimeofday () in
  if updates <> [] then
  (
    Array.iter (fun sec ->
      if Option.exists has_playlist_dir sec.current then
      (
        if !App.debug_refresh then
          Printf.eprintf "[refresh (%d) all scheduled]\n%!" sec.index;
        (* Delay refresh to reduce churn when many scans are queued *)
        sec.refresh_time <- min sec.refresh_time (now +. refresh_delay);
      )
    ) lib.sections
  );
  Array.iter (fun sec ->
    if now > sec.refresh_time then
    (
      (* Delay has passed *)
      refresh_browser sec;
      refresh_artists_albums_tracks sec ~busy: false;
    )
  ) lib.sections


let reorder sec tab sorting attr_string key set =
  Option.iter (fun (dir : dir) ->
    let s = sorting dir.view in
    if s <> [] then
    (
      let selection = Table.save_selection tab in
      sort attr_string s tab.entries;
      Table.restore_selection tab key set selection;
    )
  ) sec.current

let reorder_artists sec =
  reorder sec sec.artists (artists_sorting sec)
    Query.artist_attr_ex_string Query.artist_key (module Query.ArtistSet)

let reorder_albums sec =
  reorder sec sec.albums (albums_sorting sec)
    Query.album_attr_ex_string Query.album_key (module Query.AlbumSet)

let reorder_tracks sec =
  reorder sec sec.tracks (tracks_sorting sec)
    Query.track_attr_ex_string Query.track_key (module Query.TrackSet)


let set_views_dir_default lib = update_views lib.views_dir_default
let _set_views_album_default lib = update_views lib.views_album_default
let set_views_playlist_default lib = update_views lib.views_playlist_default

let copy_views sec =
  Option.iter (fun (current : dir) ->
    let lib = sec.library in
    let views =
      match lib.views_clip with Some x -> x | None -> make_views_for' lib "" in
    update_views views current.view.(sec.index);
    lib.views_clip <- Some views;
  ) sec.current

let paste_views sec =
  Option.iter (fun (current : dir) ->
    Option.iter (fun clip ->
      update_views current.view.(sec.index) clip
    ) sec.library.views_clip
  ) sec.current

let default_views sec =
  Option.iter (fun (current : dir) ->
    let lib = sec.library in
    let view = make_views_for' lib current.path in
    view.folded <- current.view.(sec.index).folded;
    current.view.(sec.index) <- view;
    save_dir sec current;
  ) sec.current

let template_views sec =
  Option.iter (fun (current : dir) ->
    (if is_playlist_path current.path || is_viewlist_path current.path then
      set_views_playlist_default
(*
    else if is_album_path dir.path then
      set_views_album_default
*)
    else
      set_views_dir_default
    ) sec.library current.view.(sec.index);
    save_dir sec current;
  ) sec.current

let inherit_views sec deep =
  Option.iter (fun (current : dir) ->
    Iarray.iter (
      (if deep then Data.iter_dir else (@@)) (fun dir ->
        touch_views dir.view.(sec.index);
        save_dir sec dir;
      )
    ) current.children
  ) sec.current

let propagate_views sec deep =
  Option.iter (fun (current : dir) ->
    Iarray.iter (
      (if deep then Data.iter_dir else Fun.id) (fun dir ->
        update_views dir.view.(sec.index) current.view.(sec.index);
        let custom = current.view.(sec.index).custom in
        if custom <> 0.0 then
          touch_views dir.view.(sec.index);
        save_dir sec dir;
      )
    ) current.children
  ) sec.current


(* Folding directories *)

let rec fold_dir sec dir fold =
  if fold <> dir.view.(sec.index).folded then
  (
    dir.view.(sec.index).folded <- fold;
    save_dir sec dir;
    save_browsers sec.library;
    refresh_browser sec;
    if sec.current <> None then
    (
      if fold then
      (
        (* If current dir was a sub directory, then deselect parent. *)
        Option.iter (fun (current : dir) ->
          if String.starts_with ~prefix: dir.path current.path then
          (
            Option.iter (select_dir sec)
              (Array.find_index ((==) dir) sec.browser.entries);
            refresh_artists_albums_tracks sec
          )
        ) sec.current;
      )
      else
      (
        Option.iter (fun parent ->
          if parent <> "" then
            fold_dir sec (Option.get (find_dir sec.library parent)) false
        ) dir.parent;
        (* If current dir was previously folded away, then reselect it. *)
        Option.iter (fun j -> Table.select sec.browser j j)
          (Array.find_index (fun dir -> sec.current = Some dir) sec.browser.entries)
      )
    );
  )


(* Roots *)

let make_root lib path =
  if not (File.exists path) then
    failwith (path ^ " does not exist")
  else if not (File.is_dir path) then
    failwith (path ^ " is not a directory")
  else
  (
    let dirpath = File.(path // "") in
    match
      Iarray.find_opt (fun (dir : dir) ->
        path = dir.path ||
        String.starts_with ~prefix: dirpath dir.path ||
        String.starts_with ~prefix: dir.path dirpath
      ) lib.root.children
    with
    | Some dir ->
      failwith (dirpath ^ " overlaps with " ^ dir.name ^ " (" ^ dir.path ^ ")")
    | None -> Data.make_dir dirpath (Some "") 0 (make_views_for lib dirpath)
  )

let insert_roots lib sec_opt paths pos =
  Option.iter (fun sec -> error lib (Some sec) "") sec_opt;
  let paths = Array.of_list paths in
  try
    let roots = lib.root.children in
    let roots' = Array.map (make_root lib) paths in
    let len = Iarray.length roots in
    let len' = Array.length roots' in
    lib.root.children <-
      Iarray.init (len + len') (fun i ->
        if i < pos then
          roots.$(i)
        else if i < pos + len' then
          roots'.(i - pos)
        else
          roots.$(i - len')
      );
    Atomic.set lib.scan.changed true;
    Array.iter (fun (dir : dir) -> rescan_dir lib sec_opt `Thorough dir) roots';
    refresh_all lib;
    true
  with Failure msg ->
    error lib sec_opt msg;
    false

let remove_root lib sec_opt path =
  let dirpath = File.(path // "") in
  let roots = lib.root.children in
  match Iarray.find_index (fun (root : dir) -> root.path = dirpath) roots with
  | None ->
    error lib sec_opt "Directory is not a root directory";
    false
  | Some pos ->
    Data.iter_dir (delete_dir lib) roots.$(pos);
    Array.iter (fun sec -> sec.current <- None) lib.sections;
    lib.root.children <-
      Iarray.init (Iarray.length roots - 1) (fun i ->
        roots.$(if i < pos then i else i + 1)
      );
    Atomic.set lib.scan.changed true;
    refresh_all lib;
    true

let remove_roots lib sec paths =
  List.for_all (remove_root lib sec) paths


(* Search, part 2 *)

let refresh_search sec =
  set_search' sec sec.search.text;
  refresh_artists_albums_tracks sec

let set_search sec search =
  if sec.search.text <> search then
  (
    set_search' sec search;
    refresh_search sec;
  )

let clear_search sec =
  if sec.search.text <> "" then
  (
    Edit.clear sec.search;
    sec.query <- Some Query.full_query;
    refresh_artists_albums_tracks sec;
  )


(* Playlist Editing *)

let length sec = Table.length sec.tracks
let tracks sec = sec.tracks.entries
let table sec = sec.tracks


let array_rev a =
  let len = Array.length a in
  for i = 0 to len / 2 - 1 do
    array_swap a i (len - i - 1)
  done


let save_playlist sec =
  assert (current_is_playlist sec);
  let dir = Option.get sec.current in
  let tracks = Array.map Fun.id sec.tracks.entries in
  Array.sort (fun (t1 : track) (t2 : track) -> compare t1.pos t2.pos) tracks;
  dir.tracks <- Iarray.of_array tracks;
  try
    let base_path = File.dir dir.path in
    let items =
      Array.to_list (Array.map (Track.to_m3u_item_reloc base_path) tracks) in
    let s = M3u.make_ext !Track.m3u_format items in
    File.save_safe `Bin dir.path s;
  with exn ->
    Storage.log_exn "file" exn ("writing playlist " ^ dir.path)

let make_viewlist sec (dir : dir) =
  let prefix =
    if Data.is_all dir || Data.is_viewlist dir then ""
    else "\"" ^ dir.path ^ "\" @ #filepath "
  in
  prefix ^ sec.search.text


(* Before editing, normalise playlist to pos-order to enable correct undo *)
let compare_pos (tr1 : track) (tr2 : track) = compare tr1.pos tr2.pos

let normalize_playlist sec =
  if Table.(has_selection sec.artists || has_selection sec.albums) then
  (
    Table.deselect_all sec.artists;
    Table.deselect_all sec.albums;
    refresh_artists_albums_tracks_sync sec;  (* could be slow... *)
  );
  let dir = Option.get sec.current in
  match dir.view.(sec.index).tracks.sorting with
  | (`Pos, `Asc)::_ -> `Asc
  | (`Pos, `Desc)::_ ->
    let selection = Table.save_selection sec.tracks in
    array_rev sec.tracks.entries;
    Table.restore_selection sec.tracks Query.track_key (module Query.TrackSet)
      selection;
    `Desc
  | _ ->
    let selection = Table.save_selection sec.tracks in
    Array.sort compare_pos sec.tracks.entries;
    Table.restore_selection sec.tracks Query.track_key (module Query.TrackSet)
      selection;
    `Other

let restore_playlist sec = function
  | `Asc -> ()
  | `Desc ->
    let selection = Table.save_selection sec.tracks in
    array_rev sec.tracks.entries;
    Table.restore_selection sec.tracks Query.track_key (module Query.TrackSet)
      selection
  | `Other ->
    let selection = Table.save_selection sec.tracks in
    reorder_tracks sec;
    Table.restore_selection sec.tracks Query.track_key (module Query.TrackSet)
      selection


let renumber sec i j =
  for k = i to j - 1 do
    sec.tracks.entries.(k).pos <- k
  done

let renumber_all sec =
  renumber sec 0 (length sec)


let insert sec pos tracks =  (* takes ownership of tracks *)
  assert (current_is_playlist sec);
  if tracks <> [||] then
  (
    deselect_all sec;
    let pos' =
      if pos >= Table.length sec.tracks then max_int - 1 else
      sec.tracks.entries.(pos).pos
    in
    let order = normalize_playlist sec in  (* can change entries length! *)
    let len = Table.length sec.tracks in
    let len' = Array.length tracks in
    let pos'' = min (if order = `Desc then pos' + 1 else pos') len in
    Array.iteri
      (fun i (track : track) ->
        let pos = pos'' + (if order = `Desc then len' - i - 1 else i) in
        match find_track sec.library track.path with
        | Some track' -> tracks.(i) <- {track' with pos}  (* prevent aliasing! *)
        | None ->
          track.pos <- pos;
          (* Abuse `Predet as an indication that the track isn't in lib *)
          track.status <-
            if track.status <> `Det || Data.is_separator track
            then track.status else `Predet
      ) tracks;
    Table.insert sec.tracks pos'' tracks;
    renumber sec (pos'' + len') (len + len');
    Option.iter (fun (dir : dir) ->
      dir.tracks <- Iarray.of_array sec.tracks.entries;
    ) sec.current;
    select sec pos'' (pos'' + len' - 1);
    restore_playlist sec order;
    save_playlist sec;
    refresh_artists_albums_tracks_sync sec;  (* could be slow... *)
  )

let append sec tracks =
  insert sec (Table.length sec.tracks) tracks

let remove_all sec =
  assert (current_is_playlist sec);
  if sec.tracks.entries <> [||] then
  (
    let order = normalize_playlist sec in
    Table.remove_all sec.tracks;
    Option.iter (fun (dir : dir) -> dir.tracks <- [||]) sec.current;
    restore_playlist sec order;
    save_playlist sec;
  )

let remove_if p sec n =
  assert (current_is_playlist sec);
  if n > 0 then
  (
    let order = normalize_playlist sec in
    let _js = Table.remove_if p sec.tracks n in
    renumber_all sec;
    Option.iter (fun (dir : dir) ->
      dir.tracks <- Iarray.of_array sec.tracks.entries;
    ) sec.current;
    restore_playlist sec order;
    save_playlist sec;
    refresh_artists_albums_sync sec;  (* could be slow... *)
  )

let remove_selected sec =
  remove_if (Table.is_selected sec.tracks) sec (Table.num_selected sec.tracks)

let remove_unselected sec =
  remove_if (fun i -> not (Table.is_selected sec.tracks i)) sec
    (Table.length sec.tracks - Table.num_selected sec.tracks)

let num_invalid entries =
  Array.fold_left (fun n track ->
    n + Bool.to_int (Data.is_invalid track)
  ) 0 entries

let remove_invalid sec all =
  remove_if (fun i ->
    (all || is_selected sec i) && Data.is_invalid sec.tracks.entries.(i)
  ) sec (num_invalid (if all then sec.tracks.entries else selected sec))

let remove_duplicates sec all =
  let mems = ref Set.empty in
  let dups = ref IntSet.empty in
  Array.iteri (fun i (track : track) ->
    if not (M3u.is_separator track.path) && (all || is_selected sec i) then
    (
      if Set.mem track.path !mems then
        dups := IntSet.add i !dups
      else
        mems := Set.add track.path !mems
    )
  ) sec.tracks.entries;
  remove_if (fun i -> IntSet.mem i !dups) sec (IntSet.cardinal !dups)


let replace_all sec tracks =
  if sec.tracks.entries = [||] then
    insert sec 0 tracks
  else
  (
    remove_all sec;
    insert sec 0 tracks;
    Table.drop_undo sec.tracks;
  )

let replace_map sec map all =
  Table.push_undo sec.tracks;
  let entries = sec.tracks.entries in
  Array.iteri (fun i (track : track) ->
    if all || is_selected sec i then
      match Map.find_opt track.path map with
      | None -> deselect sec i i
      | Some track' ->
        entries.(i) <- {track' with pos = track.pos};
        select sec i i;
  ) entries


let move_selected sec d =
  assert (current_is_playlist sec);
  if Table.num_selected sec.tracks > 0 then
  (
    let order = normalize_playlist sec in
    let i = Option.get (first_selected sec) in
    let j = Option.get (last_selected sec) + 1 in
    let _js = Table.move_selected sec.tracks d in
    renumber sec (max 0 (min i (i + d))) (min (length sec) (max j (j + d)));
    Array.iteri (fun i (track : track) -> track.pos <- i) sec.tracks.entries;
    restore_playlist sec order;
    save_playlist sec;
  )

let reverse_selected sec =
  assert (current_is_playlist sec);
  if Table.num_selected sec.tracks > 1 then
  (
    let order = normalize_playlist sec in
    let i = Option.get (first_selected sec) in
    let j = Option.get (last_selected sec) + 1 in
    let _js = Table.reverse_selected sec.tracks in
    renumber sec i j;
    restore_playlist sec order;
    save_playlist sec;
  )

let reverse_all sec =
  assert (current_is_playlist sec);
  let len = Table.length sec.tracks in
  if len > 1 then
  (
    let order = normalize_playlist sec in
    Table.reverse_all sec.tracks;
    renumber_all sec;
    restore_playlist sec order;
    save_playlist sec;
  )

let reorder_all sec =
  assert (current_is_playlist sec);
  Array.iteri (fun i (track : track) -> track.pos <- i) sec.tracks.entries;
  save_playlist sec


(* Playlist Repair *)

type repair_map = track list Map.t

let key_subst = List.map (fun (re, s) -> Str.regexp re, s)
  [
    "[?!]", "";            (* ignore ? and ! *)
    "\\(\u{60}\\|\u{b4}\\|\u{2018}\\|\u{2019}\\)", "'";  (* unify accents *)
    "\\(\u{201c}\\|\u{201d}\\)", "''";                   (* unify quotes *)
    "\\((.*)\\|\\[.*\\]\\|{.*}\\)", "";    (* drop possible version parts *)
    "[[{]", "(";           (* unify opening brackets *)
    "[]}]", ")";           (* unify closing brackets *)
    "\\(-\\|\u{2012}\\|\u{2013}\\|\u{2014}\\)+", "-";  (* unify unicode dashes *)
    " \\(and\\|feat[.]?\\|vs[.]?\\) ", " & ";  (* unify collaborators *)
    "\\(\\u{2026}\\|[.][.][.]\\)", " ";  (* drop dots *)
    "[.] ", " ";           (* drop trailing periods *)
    " & .+ - ", " - ";     (* drop possible collaborators *)
    "^the ", "";           (* drop possible "The" prefix *)
    "  +", " ";            (* drop repeated spaces *)
    "\\(^ \\| $\\)", "";   (* drop leading or trailing spaces *)
  ] |> List.rev

let repair_key path =
  Unicode.lowercase_utf_8 File.(remove_extension (name path)) |>
  List.fold_right (fun (re, s) -> Str.global_replace re s) key_subst |>
  Unicode.search_key_utf_8

let repair_map lib on_busy =
  let map = ref Map.empty in
  Data.iter_dir (fun dir ->
    on_busy dir;
    if Data.is_dir dir then
    (
      Iarray.iter (fun (track : Data.track) ->
        map := Map.add_to_list (repair_key track.path) track !map
      ) dir.tracks
    )
  ) lib.root;
  !map


(*
let path_distance path1 path2 =
  let rec dist names1 names2 =
    match names1, names2 with
    | name1::names1', name2::names2' when name1 = name2 -> dist names1' names2'
    | _, _ -> List.length names1 + List.length names2
  in dist (File.explode path1) (File.explode path2)
*)

let repair_path (map : repair_map) base_path path =
  let path' = M3u.absolute_path base_path path in
  if M3u.is_separator path
  || File.(exists path' && name (real path') = name path') then `Ok else
  let key = repair_key path' in
  let tracks =
    match Map.find_opt key map with
    | Some tracks -> tracks
    | None ->
      if key = "" then [] else
      (* Extend candidate set to same start letter and small edit distance *)
      let first = String.sub key 0 1 in
      Map.to_seq_from first map |>
      Seq.take_while (fun (key', _) -> key' <> "" && key'.[0] = key.[0]) |>
      Seq.filter_map (fun (key', tracks) ->
        let limit = 6 in
        if
          String.edit_distance ~limit key key'
            < min limit (String.length key / 2)
        then
          Some tracks
        else None
      ) |>
      List.of_seq |> List.flatten
  in
  if tracks = [] then `Missing else
  (* Sort by edit distance *)
  let name' = File.name path' in
  let score (track : track) =
    String.edit_distance name' (File.name track.path)
  in
  let tracks' = List.map (fun track -> score track, track) tracks in
  let tracks'' = List.sort compare tracks' in
  let best = List.hd tracks'' in
  if fst best <= 4
  && (List.tl tracks'' = [] || fst (List.nth tracks'' 1) >= 10) then
    `Replace (snd best)
  else
    `Ambiguous (List.map snd tracks'')
(*
    let score (track : track) =
      let path_score = path_distance item.path track.path in
      let time_item =
        match item.info with Some info -> float info.time | None -> 0.0
      and track_time =
        match track.format with Some format -> format.time | None ->
        match track.meta with Some meta -> meta.length | None -> 0.0
      in
      let time_score = abs (int_of_float (track_time - item_time)) in
      path_score, time_score
    in
    let cmp track1 track2 = compare (score track1) (score track2) in
    let tracks' = List.sort cmp tracks in
    `Success (List.hd tracks').path
*)


(* Undo *)

let unredo sec f list =
  if !list <> [] then
  (
    let order = normalize_playlist sec in
    f sec.tracks;
    Array.iteri (fun i (track : track) -> track.pos <- i) sec.tracks.entries;
    restore_playlist sec order;
    save_playlist sec
  )

let undo sec = unredo sec Table.pop_undo sec.tracks.undos
let redo sec = unredo sec Table.pop_redo sec.tracks.redos


(* Persistence *)

let print_section =
  let open Text.Print in
  record (fun (x : section) -> [
    "search", list string
      ((if x.search.text = "" then [""] else []) @ Edit.history x.search);
    "browser_scroll", int x.browser.vscroll;
    "browser_current",
      option string (Option.map (fun dir -> dir.path) x.current);
  ])

let parse_section u (sec : section) =
  let open Text.Parse in
  record (fun r ->
    refresh_browser sec;
    apply (r $? "search") (list string)
      (fun ss ->
        if ss <> [] then
        (
          set_search' sec (List.hd ss);
          Edit.set sec.search (List.hd ss);
          Edit.set_history sec.search (List.tl ss) [];
        )
      );
    apply (r $? "browser_scroll") (num 0 (max 0 (Table.length sec.browser - 1)))
      (fun i -> Table.set_vscroll sec.browser i 1 4);
    apply (r $? "browser_current") string
      (fun i ->
        sec.current <- None;
        Option.iter (select_dir sec)
          (Array.find_index (fun (dir : dir) -> dir.path = i)
            sec.browser.entries);
      );
    refresh_artists_albums_tracks sec;
  ) u

let print_state lib =
  let open Text.Print in
  record (fun lib -> [
    "sections", array print_section lib.sections;
    "lib_cover", bool lib.covers_shown;
    "views_dir_default", Print.views true lib.views_dir_default;
    "views_album_default", Print.views true lib.views_album_default;
    "views_playlist_default", Print.views true lib.views_playlist_default;
  ]) lib

let print_intern lib =
  let open Text.Print in
  print_state lib @@@
  record (fun lib -> [
    "sections_intern", array (record (fun (x : section) -> [
      "browser_pos", option int x.browser.pos;
      "browser_length", int (Array.length x.browser.entries);
      "browser_selected", option (pair int string)
        (Option.map (fun i -> i, x.browser.entries.(i).name)
          (selected_dir x));
      "tracks_pos", option int x.tracks.pos;
      "tracks_vscroll", int x.tracks.vscroll;
      "tracks_hscroll", int x.tracks.hscroll;
      "tracks_length", int (Array.length x.tracks.entries);
      "lib_error", string x.error;
      "lib_error_time", float x.error_time;
    ])) lib.sections;
    "root_length", int (Iarray.length lib.root.children);
  ]) lib

let parse_state lib =
  let open Text.Parse in
  record (fun r ->
    apply (r $? "views_dir_default") Parse.views
      (fun v -> lib.views_dir_default <- v);
    apply (r $? "views_album_default") Parse.views
      (fun v -> lib.views_album_default <- v);
    apply (r $? "views_playlist_default") Parse.views
      (fun v -> lib.views_playlist_default <- v);
    apply (r $? "lib_cover") bool
      (fun b -> lib.covers_shown <- b);
    apply (r $? "sections") (array Fun.id)
      (fun (us : Text.t array) ->
        for i = 0 to min (Array.length us) (Array.length lib.sections) - 1 do
          parse_section us.(i) lib.sections.(i)
        done
      );
  )
