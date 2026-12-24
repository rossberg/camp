open Audio_file

(* Program State *)

type config = Config.t
type geometry = Geometry.t
type control = Control.t
type playlist = Playlist.t
type settings = Settings.t
type library = Library.t
type filesel = Filesel.t
type popup = Popup.t
type layout = (module Layout.Window)

type t =
{
  config : config;
  geometry : geometry;
  control : control;
  playlist : playlist;
  settings : settings;
  library : library;
  filesel : filesel;
  popup : popup;
  mutable layout : layout option;
  mutable saved : File.time;
  mutable delayed : (unit -> unit) list;
}


(* Constructor *)

let make ui audio =
  {
    config = Config.make ();
    geometry = Geometry.make ui;
    control = Control.make audio;
    playlist = Playlist.make ();
    settings = Settings.make ();
    library = Library.make ();
    filesel = Filesel.make ();
    popup = Popup.make ();
    layout = None;
    saved = Unix.gettimeofday ();
    delayed = [];
  }

let delay st f = st.delayed <- f :: st.delayed


(* Focus *)

let popup_has_focus st =
  let geo = st.geometry in
  Geometry.popup_shown geo && not (Ui.has_modal_rect geo.ui)

let defocus_all st =
  if popup_has_focus st then
    Popup.defocus st.popup
  else
  (
    Playlist.defocus st.playlist;
    Settings.defocus st.settings;
    Library.defocus st.library;
    Filesel.defocus st.filesel;
  )

let focus_table st (tab : _ Table.t) =
  defocus_all st;
  Table.focus tab

let focus_edit st (ed : Edit.t) =
  defocus_all st;
  Edit.focus ed

let focus_playlist st =
  (*Library.deselect_all st.library;*)
  focus_table st st.playlist.table

let focus_settings st =
  defocus_all st;
  Edit.focus (List.hd (Settings.foci st.settings))

let focus_library st (tab : _ Table.t) =
  (*Playlist.deselect_all st.playlist;*)
  focus_table st tab

let focus_filesel st (tab : _ Table.t) =
  (*Playlist.deselect_all st.playlist;*)
  (*Library.deselect_all st.library;*)
  focus_table st tab

let foci_table f (tab : _ Table.t) = `Table, tab.focus, f tab
let foci_edit (ed : Edit.t) = `Edit, ed.focus, fun st -> focus_edit st ed

let foci_playlist (pl : Playlist.t) =
  let f = fun _ -> focus_playlist in
  [foci_table f pl.table]

let foci_settings (set : Settings.t) =
  List.map foci_edit (Settings.foci set)

let foci_section st (sec : Library.section) =
  let f tab st = focus_library st tab in
  (match st.layout with
  | None -> []
  | Some (module WindowUi) ->
    if sec.index >= Array.length WindowUi.Library.sections then [] else
    let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
    if SectionUi.Search.shown then [foci_edit sec.search] else []
  ) @
  [foci_table f sec.browser] @
  if st.geometry.log_shown = Some sec.index then [] else
  match sec.current with
  | None -> []
  | Some dir ->
    let views = dir.observer.(sec.index).views in
    (if views.artists.shown <> None && not (Library.refresh_artists_is_busy sec) then
      [foci_table f sec.artists] else []) @
    (if views.albums.shown <> None && not (Library.refresh_albums_is_busy sec) then
      [foci_table f sec.albums] else []) @
    (if views.tracks.shown <> None && not (Library.refresh_tracks_is_busy sec) then
      [foci_table f sec.tracks] else [])

let foci_library st (lib : Library.t) split =
  let secs = Array.sub lib.sections 0 (split - Bool.to_int (lib.log <> None)) in
  List.concat_map (foci_section st) (Array.to_list secs) @
  List.map (fun (log : Log.t) ->
    let f tab st = focus_library st tab in
    foci_table f log.table
  ) (Option.to_list lib.log)

let foci_filesel (fs : Filesel.t) =
  let f tab st = focus_filesel st tab in
  [foci_table f fs.dirs; foci_table f fs.files; foci_edit fs.input]

let foci_popup (pop : Popup.t) =
  List.map foci_edit (Popup.foci pop)

let foci st =
  let geo = st.geometry in
  if popup_has_focus st then foci_popup st.popup else
  (if Geometry.settings_shown geo then foci_settings st.settings else
   if Geometry.playlist_shown geo then foci_playlist st.playlist else []) @
  (if Geometry.filesel_shown geo then foci_filesel st.filesel else
   if Geometry.library_shown geo then
     foci_library st st.library geo.library_split else [])


let focus_none st =
  List.for_all (fun (_, b, _) -> not b) (foci st)

let focus_noedit st =
  List.for_all (fun (kind, b, _) -> not (b && kind = `Edit)) (foci st)

let focus_find_succ foci =
  let rec loop = function
    | (_, true, _)::f'::_ -> Some f'
    | _::fs -> loop fs
    | [] -> None
  in loop foci

let focus_switch st foci =
  let _, _, f = Option.value (focus_find_succ foci) ~default: (List.hd foci) in
  f st

let focus_next st = focus_switch st (foci st)
let focus_prev st = focus_switch st (List.rev (foci st))


(* Persistence *)

let state_file = "state.conf"
let state_header = App.name

let print_state st =
  let open Text.Print in
  record (fun st -> [
    "layout", Geometry.print_state st.geometry;
    "config", Config.print_state st.config;
    "control", Control.print_state st.control;
    "playlist", Playlist.print_state st.playlist;
    "library", Library.print_state st.library;
    "filesel", Filesel.print_state st.filesel;
    "popup", Popup.print_state st.popup;
  ]) st

let print_intern st =
  let open Text.Print in
  record (fun st -> [
    "layout", Geometry.print_intern st.geometry;
    "config", Config.print_intern st.config;
    "control", Control.print_intern st.control;
    "playlist", Playlist.print_intern st.playlist;
    "library", Library.print_intern st.library;
    "filesel", Filesel.print_intern st.filesel;
    "popup", Popup.print_intern st.popup;
  ]) st

let to_string st = Text.print (print_intern st)

let parse_state st =
  let open Text.Parse in
  record (fun r ->
    apply (r $? "layout") (Geometry.parse_state st.geometry) ignore;
    apply (r $? "config") (Config.parse_state st.config) ignore;
    apply (r $? "control") (Control.parse_state st.control) ignore;
    apply (r $? "playlist") (Playlist.parse_state st.playlist) ignore;
    apply (r $? "library") (Library.parse_state st.library) ignore;
    apply (r $? "filesel") (Filesel.parse_state st.filesel) ignore;
    apply (r $? "popup") (Popup.parse_state st.popup) ignore;
  )


(* Validation *)

let dumped_before = ref None

let check msg b = if b then [] else [msg]

let snd3 (_, x, _) = x

let ok' st =
  Config.ok st.config @
  Geometry.ok st.geometry @
  Control.ok st.control @
  Playlist.ok st.playlist @
  Library.ok st.library @
  Filesel.ok st.filesel @
  Popup.ok st.popup @
  check "at most one focus" (List.length (List.filter snd3 (foci st)) <= 1) @
  check "playlist empty when no current track"
    (st.control.current <> None || st.playlist.table.entries = [||]) @
  check "log set when shown"
    ((st.geometry.log_shown <> None) = (st.library.log <> None)) @
  check "file selection with op"
    (st.geometry.filesel_shown = (st.filesel.op <> None)) @
  check "popup modal"
    (st.geometry.popup_shown = None ||
      Ui.is_modal st.geometry.ui || Ui.has_modal_rect st.geometry.ui) @
  check "popup kind"
    ((st.geometry.popup_shown = None) = (st.popup.kind = None)) @
  check "rename modal"
    (st.library.renaming = None || Ui.is_modal st.geometry.ui) @
  []

let rec ok st =
  match ok' st with
  | errors when errors <> [] ->
    dump st (List.map ((^) "Invariant violated: ") errors);
    if !App.debug_strict then failwith "Invariant violated"
  | exception exn ->
    dump st ["Exception during validation: " ^ Printexc.to_string exn ^ "\n" ^
      Printexc.get_backtrace ()]
  | _ -> ()

and dump st errors =
  let msgs = errors @ ["State:\n" ^ to_string st] in
  if !dumped_before <> Some msgs then
  (
    if !dumped_before = None then Storage.log_clear ();
    List.iter Storage.log msgs;
    dumped_before := Some msgs;
  )


(* Persistence pt 2 *)

let save_after st tdelta =
  let now = Unix.gettimeofday () in
  if st.saved < now -. tdelta && ok' st = [] then
  (
    Storage.save_string state_file (fun () -> Text.print (print_state st));
    st.saved <- now;
  )

let save st =
  Library.save_db st.library;
  Library.save_browsers st.library;
  Playlist.save_playlist st.playlist;
  save_after st 0.0

let load st =
  Random.self_init ();

  Library.load_db st.library;
  Library.load_browsers st.library;
  Library.rescan_root st.library `Quick;
  Playlist.load_playlist st.playlist;

  Geometry.pre_init st.geometry;

  Storage.load_string_opt state_file (fun s ->
    try parse_state st (Text.parse s)
    with Text.Syntax_error _ | Text.Type_error as exn ->
      Storage.log_exn "parse" exn "while loading state"
  );
  st.saved <- Unix.gettimeofday ();

  Geometry.init st.geometry;
  Library.refresh_all st.library;

  if st.geometry.playlist_shown then focus_playlist st;
  if st.control.current = None && Playlist.length st.playlist > 0 then
  (
    st.control.current <- Table.current_opt st.playlist.table;
    Option.iter (fun track ->
      Control.switch st.control track;
    ) st.control.current;
  );

  try ok st; true with _ -> false
