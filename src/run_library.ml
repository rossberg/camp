(* Library UI *)

open Audio_file

type state = State.t
type dir = Library.dir


(* Helpers *)

let refresh_delay = 9

let (.$()) = Iarray.get

let clamp = Geometry.clamp

let fmt = Printf.sprintf

module Map = Map.Make(String)


(* Commands *)

let error_flash (st : state) =
  let (module WindowUi) = Option.get st.layout in
  WindowUi.Library.Browser.error_box ()


let rescan_all_avail (st : state) =
  st.library.root.children <> [||]
let rescan_all (st : state) mode =
  Option.iter (fun dir ->
    if Data.is_dir dir then Library.rescan_dirs st.library mode [|dir|]
  ) st.library.current

let rescan_one_avail (st : state) =
  st.library.current <> None && rescan_all_avail st
let rescan_one (st : state) mode =
  Option.iter (fun dir ->
    if Data.is_dir dir then Library.rescan_dirs st.library mode [|dir|]
  ) st.library.current

let insert_avail (st : state) =
  not st.geometry.filesel_shown
let insert (st : state) =
  Run_filesel.filesel st `Dir `Read "" "" (fun path ->
    let roots = st.library.root.children in
    if not (Library.insert_roots st.library [path] (Iarray.length roots)) then
      error_flash st;
    State.focus_library st st.library.browser;
  )

let rename_avail (st : state) i_opt =
  match i_opt with
  | None -> false
  | Some i -> not (Data.is_all st.library.browser.entries.(i))

let rename (st : state) i_opt =
  Option.iter (fun i ->
    if i > 0 then
    (
      let dir = st.library.browser.entries.(i) in
      State.defocus_all st;
      Edit.focus st.library.rename;
      Edit.set st.library.rename dir.name;
      Ui.modal st.geometry.ui "lib.rename";
      Library.start_rename st.library i;
    )
  ) i_opt


let reverse_avail (st : state) =
  match st.library.current with
  | None -> false
  | Some dir -> not dir.view.folded && Iarray.length dir.children > 1

let reverse (st : state) =
  Option.iter (fun (dir : dir) ->
    Library.reverse_dir st.library dir
  ) st.library.current


let remove_avail (st : state) =
  Library.current_is_root st.library

let remove (st : state) =
  Option.iter (fun (dir : dir) ->
    if not (Library.remove_roots st.library [dir.path]) then
      error_flash st
  ) st.library.current

let remove_list_avail (st : state) =
  Library.current_is_playlist st.library ||
  Library.current_is_viewlist st.library

let remove_list (st : state) =
  let lib = st.library in
  Option.iter (fun (dir : dir) ->
    if Data.is_playlist dir && dir.tracks <> [||] then
    (
      Library.error lib "Playlist is not empty";
      error_flash st;
    )
    else
    (
      assert (Data.is_playlist dir || Data.is_viewlist dir);
      (try File.delete dir.path with Sys_error msg ->
        Library.error lib ("Error deleting file " ^ dir.path ^ ", " ^ msg);
        error_flash st;
      );
      if not (Library.remove_dir lib dir.path) then
        error_flash st
      else
        Library.refresh_artists_albums_tracks lib
    )
  ) lib.current


let create_list (st : state) ext s view_opt path =
  let lib = st.library in
  (match Library.find_dir lib File.(dir path // "") with
  | None ->
    Library.error lib
      ("Error creating file " ^ path ^ ", path is outside library");
    error_flash st;
  | Some parent ->
    let path =
      if String.lowercase_ascii (File.extension path) = ext
      then path
      else path ^ ext
    in
    File.save `Bin path s;
    match Library.insert_dir lib path with
    | None -> raise (Sys_error "library is out of sync")
    | Some dir ->
      Library.fold_dir lib parent false;
      Option.iter (fun view -> dir.view <- view) view_opt;
      if view_opt = None then Library.clear_search lib;
      State.focus_library st lib.browser;
      Option.iter (Library.select_dir lib)
        (Array.find_index ((==) dir) lib.browser.entries)
  );
  State.focus_table st lib.tracks

let create_playlist_avail (st : state) =
  Library.current_is_dir st.library &&
  not (Library.current_is_all st.library)

let create_playlist (st : state) =
  Option.iter (fun (dir : dir) ->
    let path = if Data.is_dir dir then dir.path else File.dir dir.path in
    Run_filesel.filesel st `File `Write path ".m3u"
      (create_list st ".m3u" "" None);
  ) st.library.current

let create_viewlist_avail (st : state) =
  st.library.tracks.entries <> [||] &&
  ( st.library.search.text <> "" ||
    Table.num_selected st.library.artists > 0 ||
    Table.num_selected st.library.albums > 0 )

let create_viewlist (st : state) =
  Option.iter (fun (dir : dir) ->
    let query = Library.make_viewlist st.library dir in
    let view = Library.clone_views dir.view in
    let path = if Data.is_dir dir then dir.path else File.dir dir.path in
    Run_filesel.filesel st `File `Write path ".m3v"
      (create_list st ".m3v" query (Some view));
  ) st.library.current


let copy_view_avail (st : state) = st.library.current <> None
let copy_view (st : state) =
  Library.copy_views st.library;
  State.save st

let paste_view_avail (st : state) =
  st.library.current <> None && st.library.views_clip <> None
let paste_view (st : state) =
  Library.paste_views st.library

let propagate_view_avail (st : state) =
  st.library.current <> None &&
  Iarray.length (Option.get st.library.current).children > 0
let propagate_view (st : state) =
  Library.propagate_views st.library true true

(*
let inherit_view_avail (st : state) = propagate_view_avail st
let inherit_view (st : state) =
  Library.propagate_views st.library false true

let disinherit_view_avail (st : state) = propagate_view_avail st
let disinherit_view (st : state) =
  Library.inherit_views st.library true false
*)

(*
let copy_view (st : state) (parent : dir) =
  Option.iter (fun (current : dir) ->
    if parent != current then
    (
      Library.update_views parent.view current.view;
      parent.view.custom <- true;
      Library.save_dir st.library parent;
    );
    Iarray.iter (fun child ->
      Data.iter_dir (fun dir ->
        Library.update_views child.view parent.view;
        dir.view.custom <- false;
        Library.save_dir st.library dir;
      ) child;
      child.view.custom <- true;
    ) parent.children
  ) st.library.current
*)


let playlists_avail (st : state) =
  st.library.log = None &&
  match st.library.current with
  | None -> false
  | Some dir -> Data.exists_dir Data.is_playlist dir

let playlists_modify f g (st : state) dir_opt =
  Option.iter (fun dir ->
    let lib = st.library in
    if Option.exists ((==) dir) lib.current
    && Library.current_is_plain_playlist lib then
      g st (Run_view.tracks_view st) true
    else
      f st dir
  ) dir_opt

let absolute_playlist_avail = playlists_avail
let absolute_playlist = Run_view.(playlists_modify absolute_dir absolute_view)

let relative_playlist_avail = playlists_avail
let relative_playlist = Run_view.(playlists_modify relative_dir relative_view)

let driveless_playlist_avail = playlists_avail
let driveless_playlist = Run_view.(playlists_modify driveless_dir driveless_view)

let portable_playlist_avail = playlists_avail
let portable_playlist = Run_view.(playlists_modify portable_dir portable_view)

let repair_playlist_avail = playlists_avail
let repair_playlist = Run_view.(playlists_modify repair_dir repair_view)


(* Drag & Drop *)

let drag_on_browser (st : state) =
  let geo = st.geometry in
  if geo.library_shown then
  (
    let lib = st.library in
    let browser = lib.browser in
    let (module WindowUi) = Option.get st.layout in

    Option.iter (function
      | (Some i, _)->
        let dir = browser.entries.(i) in
        if Data.is_playlist dir then
        (
          (* Drag over playlist browser entry: highlight target entry *)
          Ui.delay geo.ui
            (fun () -> WindowUi.Library.Browser.drag `Inside browser)
        )
      | _ -> ()
    ) (WindowUi.Library.Browser.mouse [||] browser)
  )

let drop_on_browser (st : state) tracks =
  let geo = st.geometry in
  if geo.library_shown then
  (
    let lib = st.library in
    let browser = lib.browser in
    let (module WindowUi) = Option.get st.layout in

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
          if Library.selected_dir lib = Some i then
          (
            Library.deselect_dir lib;  (* force reload *)
            Library.select_dir lib i;
            (*if st.playlist.table.focus then Library.deselect_all lib;*)
            Library.refresh_artists_albums_tracks lib;
          );
        )
      | _ -> ()
    ) (WindowUi.Library.Browser.mouse [||] browser)
  )


(* Browser *)

let run_browser (st : state) =
  let lib = st.library in
  let geo = st.geometry in
  let win = Ui.window geo.ui in

  let (module WindowUi) = Option.get st.layout in
  let module LibraryUi = WindowUi.Library in
  let module BrowserUi = LibraryUi.Browser in

  let browser = lib.browser in
  let entries = browser.entries in  (* could change concurrently *)

  if Library.rescan_busy lib <> None && Run_view.spin_changed st then
    Table.dirty browser;   (* to draw spinner *)

  let playing_path =
    match st.control.current with Some track -> track.path | None -> "" in
  let pp_entry i =
    let dir = entries.(i) in
    let spinning =
      match Library.rescan_busy lib with
      | None -> false
      | Some path ->
        path = dir.path ||
        dir.view.folded && String.starts_with ~prefix: dir.path path
    in
    let spin = if not spinning then "" else " " ^ Run_view.spin st
    and folded = if dir.children = [||] then None else Some dir.view.folded
    and c =
      if dir.path = File.(dir playing_path // "")
      || dir.view.folded && String.starts_with ~prefix: dir.path playing_path
      then `White
      else Ui.text_color geo.ui
    in dir.nest, folded, c, dir.name ^ spin
  in

  let dir = Library.selected_dir lib in
  (match BrowserUi.table browser pp_entry (lib.log = None) with
  | `None | `Scroll | `Move _ | `Abort -> ()

  | `Select ->
    (* TODO: allow multiple selections *)
    Library.error lib "";
    State.focus_library st browser;
    if Library.selected_dir lib <> dir then
    (
      (match Library.selected_dir lib with
      | None -> Library.deselect_dir lib
      | Some i -> Library.select_dir lib i  (* do bureaucracy *)
      );
      (*Library.deselect_all lib;*)
      Library.refresh_artists_albums_tracks lib;
    );

  | `Fold i ->
    (* Click on triangle: fold/unfold entry *)
    Library.error lib "";
    let dir = browser.entries.(i) in
    Library.fold_dir st.library dir (not dir.view.folded);

  | `Click (Some i, _) ->
    Library.error lib "";
    if Api.Mouse.is_pressed `Left then State.focus_library st browser;
    if Library.selected_dir lib <> dir then
    (
      (* Click on different dir name: switch view *)
      (match Library.selected_dir lib with
      | None -> Library.deselect_dir lib
      | Some i -> Library.select_dir lib i  (* do bureaucracy *)
      );
      (*if st.playlist.table.focus then Library.deselect_all lib;  (* can this happen? *)*)
      Library.refresh_artists_albums_tracks lib;
    );
    if Api.Mouse.is_pressed `Left && Api.Key.are_modifiers_down [`Shift] then
    (
      (* Shift-Click on dir name: rename *)
      rename st (Some i)
    )
    else if
      Api.Mouse.(is_pressed `Left &&
        (is_double_click `Left || is_triple_click `Left))
    then
    (
      (* Double/triple-click on directory name: send track view to playlist *)
      let triple = Api.Mouse.is_triple_click `Left in
      let cmd = Api.Key.is_modifier_down `Command in
      let is_sel = Table.is_selected browser i in
      let run () =
        (* May be asynchronous; pre-compute all but selected_tracks *)
        if not cmd then
          Run_view.queue_on_playlist st lib.tracks.entries
            (if triple then `Replace else `Jump)
        else if is_sel && not triple then
          Run_view.queue_on_playlist st lib.tracks.entries
            `Queue
      in
      let n_artists = Table.num_selected lib.artists in
      let n_albums = Table.num_selected lib.albums in
      if n_artists <> 0 && n_artists <> Table.length lib.artists
      || n_albums <> 0 && n_albums <> Table.length lib.albums then
      (
        Table.deselect_all lib.artists;   (* deactivate inner filters *)
        Table.deselect_all lib.albums;
        Library.refresh_albums_tracks lib ~after: run;  (* could be slow... *)
      )
      else if cmd then
        Library.refresh_tracks lib ~after: run  (* could be slow... *)
      else
        run ()
    )

  | `Click (None, _) ->
    (* Click into empty space: deselect everything *)
    Library.error lib "";
    Library.deselect_dir lib;
    if Api.Mouse.is_pressed `Left then State.focus_library st browser;

  | `Drag (_, motion, traj) ->
    (* Drag: adjust cursor *)
    if Api.Key.are_modifiers_down [] then
    (
      (* State.focus_library browser st; *)  (* don't steal after double-click! *)
      if lib.tracks.entries <> [||] then
      (
        let outside =
          match traj with
          | `Inside | `Inward -> false
          | `Outward | `Outside -> true
        in
        if motion <> `Unmoved then Run_view.set_drop_cursor st outside;
        Run_view.drag_on_playlist st;
      );

      (* Intra-browser drag *)
      Option.iter (function
        | (Some i, _) when Library.selected_dir lib <> Some i ->
          Option.iter (fun j ->
            let dir = browser.entries.(j) in
            if
              i = Table.length browser && Data.is_root dir ||
              browser.entries.(i).parent = dir.parent
            then
            (
              (* Drag over sibling: reorder entry *)
              Api.Mouse.set_cursor (Ui.window geo.ui) `Point;
              BrowserUi.drag `Above browser;
            )
            else
            (
              (* Drag over other browser entry *)
              drag_on_browser st;
            )
          ) (Library.selected_dir lib)
        | _ -> ()
      ) (BrowserUi.mouse [||] browser)
    )

  | `Drop ->
    (* Drop originating from browser *)
    if Api.Key.are_modifiers_down [] then
    (
      (* Drop onto playlist: send directory contents to playlist *)
      let tracks = lib.tracks.entries in
      Run_view.drop_on_playlist st tracks;

      (* Intra-browser drop *)
      Option.iter (function
        | (Some i, _) when Library.selected_dir lib <> Some i ->
          Option.iter (fun j ->
            let dir = browser.entries.(j) in
            if
              i = Table.length browser && Data.is_root dir ||
              browser.entries.(i).parent = dir.parent
            then
            (
              (* Drop on sibling: reorder entry *)
              let parent = Option.get (Library.find_parent lib dir) in
              let pos = Library.find_parent_pos lib dir in
              let pos' =
                if i = Table.length browser
                then Iarray.length lib.root.children
                else Library.find_parent_pos lib entries.(i)
              in
              Library.move_dir lib parent pos
                (if pos' > pos then pos' - 1 else pos');
            )
            else
            (
              (* Drop on other browser entry *)
              drop_on_browser st tracks;
            )
          ) (Library.selected_dir lib)
        | _ -> ()
      ) (BrowserUi.mouse [||] browser)
    )

  | `Menu _ ->
    (* Right-click on browser: context menu *)
    Library.error lib "";
    State.focus_library st browser;
    if Library.selected_dir lib <> dir then
    (
      (* Click on different dir name: switch view *)
      (match Library.selected_dir lib with
      | None -> Library.deselect_dir lib
      | Some i -> Library.select_dir lib i  (* do bureaucracy *)
      );
      (*Library.deselect_all lib;*)
      Library.refresh_artists_albums_tracks lib;
    );
    let c = Ui.text_color geo.ui in
    let all, quant =
      if lib.current = None then true, " All" else false, "" in
    let pls =
      if lib.current = None || Library.current_is_playlist lib then "" else "s" in
    let _templ =
      if Library.(current_is_playlist lib || current_is_viewlist lib) then
        "Playlists"
      else if Library.current_is_album lib then
        "Album Folders"
      else
        "Folders"
    in
    Run_popup.command_menu st (Iarray.concat [
      [|
        `Entry (c, "Rescan" ^ quant ^ " Quick", Layout.KeyBind.rescan,
          if all then rescan_all_avail st else rescan_one_avail st),
          (fun () -> (if all then rescan_all else rescan_one) st `Quick);
        `Entry (c, "Rescan" ^ quant ^ " Thorough", Layout.KeyBind.rescan2,
          if all then rescan_all_avail st else rescan_one_avail st),
          (fun () -> (if all then rescan_all else rescan_one) st `Thorough);
        `Separator, ignore;
        `Entry (c, "Add Root...", Layout.KeyBind.add_dir, insert_avail st),
          (fun () -> insert st);
        `Entry (c, "Remove Root", Layout.KeyBind.del_dir, remove_avail st),
          (fun () -> remove st);
        `Separator, ignore;
        `Entry (c, "Create Playlist...", Layout.KeyBind.new_dir, create_playlist_avail st),
          (fun () -> create_playlist st);
        `Entry (c, "Create Viewlist...", Layout.KeyBind.view_dir, create_viewlist_avail st),
          (fun () -> create_playlist st);
        `Entry (c, "Rename", Layout.KeyBind.name_dir, rename_avail st (Library.selected_dir lib)),
          (fun () -> rename st (Library.selected_dir lib));
        `Entry (c, "Remove " ^
          (if Library.current_is_viewlist lib then "Viewlist" else "Playlist"),
          Layout.KeyBind.del_dir, remove_list_avail st),
          (fun () -> remove_list st);
        `Entry (c, "Reverse Subfolders", Layout.KeyBind.rev_dir, reverse_avail st),
          (fun () -> reverse st);
        `Separator, ignore;
        `Entry (c, "Repair Playlist" ^ pls ^ "...", Layout.KeyBind.repair_dir, repair_playlist_avail st),
          (fun () -> repair_playlist st st.library.current);
        `Entry (c, "Turn Playlist" ^ pls ^ " Absolute...", Layout.KeyBind.na, absolute_playlist_avail st),
          (fun () -> absolute_playlist st st.library.current);
        `Entry (c, "Turn Playlist" ^ pls ^ " Relative...", Layout.KeyBind.na, relative_playlist_avail st),
          (fun () -> relative_playlist st st.library.current);
      |];
      if not (Sys.win32 || Sys.cygwin) then [||] else
      [|
        `Entry (c, "Turn Playlist" ^ pls ^ " Driveless...", Layout.KeyBind.na, driveless_playlist_avail st),
          (fun () -> driveless_playlist st st.library.current);
        `Entry (c, "Turn Playlist" ^ pls ^ " Portable...", Layout.KeyBind.na, portable_playlist_avail st),
          (fun () -> portable_playlist st st.library.current);
      |];
      [|
        `Separator, ignore;
        `Entry (c, "Search...", Layout.KeyBind.search, lib.current <> None),
          (fun () -> State.focus_edit st lib.search);
      |];
      if lib.current = None then [||] else
      [|
        `Separator, ignore;
        `Entry (c, "Copy View", Layout.KeyBind.na, copy_view_avail st),
          (fun () -> copy_view st);
        `Entry (c, "Paste View", Layout.KeyBind.na, paste_view_avail st),
          (fun () -> paste_view st);
        `Entry (c, "Apply View to All Subfolders", Layout.KeyBind.na, propagate_view_avail st),
          (fun () -> propagate_view st);
      |];
(*
      Iarray.map (fun (parent : dir) ->
        let target = if parent.parent = None then "" else " Subfolders of " ^ parent.name in
        `Entry (c, "Apply View to All" ^ target, Layout.KeyBind.na, propagate_view_avail st parent),
          (fun () -> propagate_view st parent);
      ) (Iarray.of_list (current :: Library.find_parents lib current));
*)
    ])
  );

  let entries = browser.entries in  (* might have changed from un/folding *)

  (* Browser entry renaming *)
  let rename_had_focus = lib.rename.focus in
  Option.iter (fun i ->
    Ui.nonmodal geo.ui "lib.browser/rename";
    let dir = entries.(i) in
    let folded = if dir.children = [||] then None else Some dir.view.folded in
    let area = BrowserUi.Rename.area browser i dir.nest folded in

    BrowserUi.Rename.box area;
    let _ = BrowserUi.Rename.edit area 0 (Ui.text_color geo.ui) lib.rename in
    if Api.Key.is_released `Escape then
    (
      Library.end_rename lib false;
      Edit.defocus lib.rename;
      State.focus_table st browser;
    )
    else if Api.Key.(is_released `Return || is_released `Enter)
    || Api.Mouse.is_released `Left && not (Ui.mouse_over geo.ui area) then
    (
      Library.end_rename lib (dir.name <> lib.rename.text);
      dir.name <- lib.rename.text;
      Edit.defocus lib.rename;
      State.focus_table st browser;
    )
    else
      Ui.modal geo.ui "lib.browser/rename"
  ) lib.renaming;

  (* Keys *)
  if BrowserUi.Key.rename (browser.focus && not rename_had_focus) then
  (
    (* Return or Enter key pressed: rename dir *)
    Library.error lib "";
    if not (Library.current_is_all lib) then
      rename st (Library.selected_dir lib)
  );

  if BrowserUi.Key.fold browser.focus then
  (
    (* Space key pressed: fold/unfold dir *)
    Library.error lib "";
    if not (Library.current_is_all lib) then
      Option.iter (fun (dir : dir) ->
        Library.fold_dir lib dir (not dir.view.folded)
      ) lib.current
  );

  (* Browser drag & drop *)
  let dropped = Api.Files.dropped win in
  if dropped <> [] then
  (
    Option.iter (function (pos_opt, _) ->
      let pos =
        match pos_opt with
        | Some i when not (Data.is_all entries.(i)) ->
          Library.find_parent_pos lib entries.(i)
        | _ -> Iarray.length lib.root.children
      in
      if not (Library.insert_roots lib dropped pos) then
        error_flash st;
    ) (BrowserUi.mouse [||] browser)
  );

  (* Scanning indicator *)
  LibraryUi.Scan.label ();
  LibraryUi.Scan.indicator (Library.rescan_busy lib <> None);
  if LibraryUi.Scan.button () then
  (
    let shift = Api.Key.is_modifier_down `Shift in
    if shift then
      (* Scanning indicator shift-clicked: purge cached covers *)
      Library.purge_covers lib;

    if Library.rescan_busy lib = None then
    (
      (* Inactive scanning indicator clicked: rescan *)
      Library.error lib "";
      let mode = if shift then `Thorough else `Quick in
      match Library.selected_dir lib with
      | None -> Library.rescan_root lib mode
      | Some i ->
        let dir = entries.(i) in
        if Data.is_dir dir then Library.rescan_dirs lib mode [|dir|]
    )
  );

  (* Browse modes *)
  let have_dir = lib.current <> None in
  let default =
    if Array.length entries > 0 then entries.(0) else
    Data.make_dir "" None 0 (Library.make_views ())
  in
  let dir = Option.value lib.current ~default in
  let view = dir.view in
  let cycle_shown = function
    | None -> Some `Table
    | Some `Table -> Some `Grid
    | Some `Grid -> None
  in

  let nothing_shown (view : Library.views) =
    view.artists.shown = None &&
    view.albums.shown = None &&
    view.tracks.shown = None
  in

  let artists = have_dir && view.artists.shown <> None in
  LibraryUi.Toggle.Artists.label ();
  LibraryUi.Toggle.Artists.indicator artists;
  let artists' =
    LibraryUi.Toggle.Artists.button (if have_dir then Some artists else None) in
  if have_dir && artists' <> artists then
  (
    (* Click on Artists button: toggle artist pane *)
    Library.error lib "";
    view.artists.shown <- if artists' then Some `Table else None;
    view.custom <- true;
    if nothing_shown view then
      view.artists.shown <- Some `Table;
    if view.artists.shown = None && Table.has_selection lib.artists then
    (
      Table.deselect_all lib.artists;
      Library.refresh_albums_tracks lib;
    );
    Library.save_dir lib dir;
  );

  let albums = have_dir && view.albums.shown <> None in
  LibraryUi.Toggle.Albums.label ();
  LibraryUi.Toggle.Albums.indicator1 (albums && view.albums.shown = Some `Table);
  LibraryUi.Toggle.Albums.indicator2 (albums && view.albums.shown = Some `Grid);
  let albums' =
    LibraryUi.Toggle.Albums.button (if have_dir then Some albums else None) in
  if have_dir && albums' <> albums then
  (
    (* Click on Albums button: toggle artist pane *)
    Library.error lib "";
    view.albums.shown <- cycle_shown view.albums.shown;
    view.custom <- true;
    if nothing_shown view then
      view.albums.shown <- Some `Table;
    if view.albums.shown = None && Table.has_selection lib.albums then
    (
      Table.deselect_all lib.albums;
      Library.refresh_tracks lib;
    );
    Library.save_dir lib dir;
  );

  let tracks = have_dir && view.tracks.shown <> None in
  LibraryUi.Toggle.Tracks.label ();
  LibraryUi.Toggle.Tracks.indicator1 (tracks && view.tracks.shown = Some `Table);
  LibraryUi.Toggle.Tracks.indicator2 (tracks && view.tracks.shown = Some `Grid);
  let tracks' =
    LibraryUi.Toggle.Tracks.button (if have_dir then Some tracks else None) in
  if have_dir && tracks' <> tracks then
  (
    (* Click on Tracks button: toggle artist pane *)
    Library.error lib "";
    view.tracks.shown <- cycle_shown view.tracks.shown;
    view.custom <- true;
    if nothing_shown view then
      view.tracks.shown <- Some `Table;
    if view.tracks.shown = None && Table.has_selection lib.tracks then
    (
      Table.deselect_all lib.tracks;
    );
    Library.save_dir lib dir;
  );

  (* Search *)
  LibraryUi.Search.label ();
  LibraryUi.Search.box ();

  if LibraryUi.Search.key () then
  (
    (* Search button pressed: focus search *)
    Library.error lib "";
    Library.focus_search lib;
  )
  else if LibraryUi.Search.button () then
  (
    (* Click on Search label: clear and focus search *)
    Library.error lib "";
    Library.clear_search lib;
    State.focus_edit st lib.search;
  );

  let search = lib.search.text in
  let erroneous = search <> "" && lib.query = Some Query.empty_query in
  let c = Ui.(if erroneous then error_color else text_color) geo.ui in
  let _ = LibraryUi.Search.edit c lib.search in
  if lib.search.focus then
  (
    (* Have or gained focus: make sure it's consistent *)
    State.focus_edit st lib.search;
  );
  if lib.search.text <> search then
  (
    (* Changed search text: update search in dir *)
    Library.error lib "";
    Library.refresh_search lib;
  );

  if LibraryUi.Search.context () then
  (
    Library.error lib "";
    let rec nub = function
      | [] -> []
      | x::xs -> x :: nub (List.filter ((<>) x) xs)
    in
    let c = Ui.text_color geo.ui in
    let history = Edit.history lib.search in
    let history' = nub history in
    Run_popup.command_menu st ([
      `Entry (c, "Clear Search", Layout.KeyBind.clear_search,
        lib.search.text <> ""),
        (fun () -> Library.clear_search lib; State.focus_edit st lib.search);
      `Entry (c, "Clear Search History", Layout.KeyBind.clear_history,
        history <> []),
        (fun () ->
          Library.clear_search lib;
          Edit.clear_history lib.search;
          State.focus_edit st lib.search;
        );
    ] @ (
      if history = [] then [] else [`Separator, ignore]
    ) @ List.map (fun s ->
      `Entry (c, "Search for " ^ s, Layout.KeyBind.na, true),
        (fun () -> Library.set_search lib s; State.focus_edit st lib.search)
    ) history' |> Iarray.of_list)
  )


(* Views *)

let convert_sorting columns sorting =
  let index attr = Iarray.find_index (fun (a, _) -> a = attr) columns in
  List.filter_map (fun (attr, order) ->
    match index attr with
    | Some i -> Some (i, order)
    | None -> None
  ) sorting


let run_view (st : state)
    layout
    (tab : _ Table.t) busy_tab dep_tab
    refresh_is_busy refresh_deps
    reorder (view : (_, [< Data.any_attr_ex]) Library.view) (views : Library.views)
    kind attr_string prim_attr all_attrs row_attr
    path_of text_of color_of
    selected_tracks clicked_tracks
    is_filter editable zoom make_view =
  let lib = st.library in
  let geo = st.geometry in
  let win = Ui.window geo.ui in

  let area, table, grid, mouse, _grid_mouse, spinner = layout () in

  let busy = refresh_is_busy lib in
  let tab = if busy then busy_tab else tab in
  let mode = Option.get view.shown in
  let old_selected = tab.selected in
  let cols =
    Iarray.map (fun (attr, cw) -> cw, Library.attr_align attr) view.columns in
  let headings =
    Iarray.map (fun (attr, _) -> Library.attr_name attr) view.columns in

  if mode = `Grid && Api.Draw.frame win mod refresh_delay = 0 then
    Table.dirty tab;  (* to capture cover updates *)

  let entries = tab.entries in  (* could change concurrently *)
  let pp_row i =
    let entry = entries.(i) in
    color_of entry,
    Iarray.map (fun (attr, _) ->
      match (attr :> Data.any_attr_ex) with
      | `Cover ->
        if not lib.covers_shown then `Text "" else
        (match Library.load_cover lib win (path_of entry) with
        | Some img -> `Image img
        | None -> `Text ""
        )
      | _ -> `Text (String.trim (attr_string entry attr))
    ) view.columns
  in

  let pp_cell i =
    let entry = entries.(i) in
    let img =
      match Library.load_cover lib win (path_of entry) with
      | Some img -> img
      | None -> Ui.nocover geo.ui
    in img, color_of entry, text_of entry
  in

  let sorting = convert_sorting view.columns view.sorting in
  let header = Some (headings, sorting) in
  (match
    match mode with
    | `Table -> table cols header tab pp_row
    | `Grid -> grid header tab pp_cell
  with
  | `None | `Scroll -> ()

  | `Select ->
    (* New selection: grab focus, update filter *)
    Library.error lib "";
    State.focus_library st tab;
    refresh_deps lib;

  | `Sort i ->
    (* Click on column header: reorder view accordingly *)
    Library.error lib "";
    let attr = fst view.columns.$(i) in
    let k =
      Bool.to_int (Api.Key.is_modifier_down `Shift) +
      Bool.to_int (Api.Key.is_modifier_down `Alt) * 2 +
      Bool.to_int (Api.Key.is_modifier_down `Command) * (-4)
    in
    view.sorting <- Data.insert_sorting prim_attr attr k 4 view.sorting;
    views.custom <- true;
    Option.iter (Library.save_dir lib) lib.current;
    reorder lib;

  | `Resize ([|h|] : _ iarray) when mode = `Grid ->
    (* Grid resizing: update grid size *)
    Library.error lib "";
    geo.grid <- h;

  | `Resize ws ->
    (* Column resizing: update column widths *)
    Library.error lib "";
    view.columns <-
      Iarray.mapi (fun i (attr, _) -> attr, ws.$(i)) view.columns;
    views.custom <- true;
    Option.iter (Library.save_dir lib) lib.current;

  | `Reorder perm ->
    (* Column reordering: update columns *)
    Library.error lib "";
    view.columns <- Data.permute perm view.columns;
    views.custom <- true;
    Option.iter (Library.save_dir lib) lib.current;

  | `Click loc when Api.Mouse.(is_pressed `Left &&
      (is_double_click `Left || is_triple_click `Left)) ->
    (* Double/triple-click on entry: send tracks to playlist *)
    Library.error lib "";
    Option.iter (fun i ->
      let triple = Api.Mouse.is_triple_click `Left in
      let cmd = Api.Key.is_modifier_down `Command in
      let is_sel = Table.is_selected tab i in
      let clicked_tracks = if is_sel then [||] else clicked_tracks lib i in
      let run () =
        (* May be asynchronous; pre-compute all but selected_tracks *)
        if not cmd then
          Run_view.queue_on_playlist st (selected_tracks lib)
            (if triple then `Replace else `Jump)
        else if not triple then
          let tracks = if is_sel then selected_tracks lib else clicked_tracks in
          Run_view.queue_on_playlist st tracks `Queue
      in
      let n = Table.num_selected dep_tab in
      let part_sel = n <> 0 && n <> Table.length dep_tab in
      if part_sel then Table.deselect_all dep_tab;  (* deactivate inner filter *)
      if is_filter && (part_sel || cmd) then
        Library.refresh_tracks lib ~after: run  (* could be slow... *)
      else
        run ()
    ) (fst loc)

  | `Click loc ->
    (* Single-click: grab focus, update filter *)
    Library.error lib "";
    if Api.Mouse.is_pressed `Left then
    (
      State.focus_library st tab;
      match loc with
      | Some i, Some j
        when mode = `Table
        && (fst view.columns.$(j) :> Data.any_attr_ex) = `Cover ->
        (* Click on cover cell: open zoom popup *)
        Option.iter (Run_popup.zoom st) (zoom entries.(i));
      (* Don't do zoom pop-up on grid, since that interferes with drag & drop
      | Some i, None when mode = `Grid ->
        (* Click on grid cell: open zoom popup *)
        Option.iter (Run_popup.zoom st) (zoom entries.(i));
      *)
      | _ -> ()
    );

    if not (Table.IntSet.equal tab.selected old_selected) then
      refresh_deps lib;

  | `Move delta ->
    (* Cmd-cursor movement: move selection *)
    Library.error lib "";
    if editable then
      Library.move_selected lib delta;

  | `Drag (delta, motion, traj) ->
    (* Drag: adjust cursor *)
    if Api.Key.are_modifiers_down [] then
    (
      (* State.focus_library tab st; *)  (* don't steal after double-click! *)
      if Table.num_selected tab > 0 && lib.tracks.entries <> [||] then
      (
        let outside =
          match traj with
          | `Inside | `Inward -> false
          | `Outward | `Outside -> true
        in
        if motion <> `Unmoved then Run_view.set_drop_cursor st outside;
        if outside || not editable then
        (
          Run_view.drag_on_playlist st;
          drag_on_browser st;
        );

        if editable then
        (
          (* Invariant as for playlist view *)
          if motion = `Moving then
          (
            (* Start of drag & drop: remember original configuration *)
            Table.push_undo lib.tracks;
          );
          (match traj with
          | `Outward ->
            (* Leaving area: snap back to original state *)
            Library.undo lib;
            Library.save_playlist lib;
          | `Inward ->
            (* Reentering area: restore updated state *)
            Library.redo lib
          | `Inside | `Outside -> ()
          );

          (* Positional movement *)
          if delta <> 0 then
          (
            match traj with
            | `Inside | `Inward ->
              Library.move_selected lib delta;
              (* Erase intermediate new state *)
              Table.drop_undo lib.tracks;
            | `Outside | `Outward -> ()  (* ignore *)
          );
        )
        else if not outside && delta <> 0 then
          Run_view.drag_on_tracks_error st
      )
    );

  | `Drop ->
    if Api.Key.are_modifiers_down [] then
    (
      if Ui.mouse_over geo.ui area then
      (
        (* Dropping inside own view: drop aux undo if no change *)
        if editable then
          Table.clean_undo lib.tracks
      )
      else
      (
        (* Drag & drop originating from current view *)

        (* Dropping outside own view: drop aux redo for new state *)
        if editable then
          Table.drop_redo lib.tracks;

        (* Drag & drop onto playlist or browser: send tracks to playlist *)
        let tracks = selected_tracks lib in
        Run_view.drop_on_playlist st tracks;
        drop_on_browser st tracks;
      )
    )

  | `Abort ->
    if Api.Key.are_modifiers_down [] && editable then
    (
      if Ui.mouse_over geo.ui area then
      (
        (* Aborting inside own view: snap back to original state *)
        Library.undo lib;
        Library.save_playlist lib;
      )
      else
      (
        (* Aborting outside own view: drop aux redo for new state *)
        Table.drop_redo lib.tracks;
      )
    )

  | `Menu (i_opt, j_opt) ->
    (* Right-click on content: context menu *)
    if lib.current <> None then
    (
      Library.error lib "";
      State.focus_library st tab;
      if not (Table.IntSet.equal tab.selected old_selected) then
        refresh_deps lib;
      let cell_search =
        match i_opt, j_opt with
        | Some i, Some j ->
          let s = attr_string entries.(i) (fst view.columns.$(j)) in
          if s = "" then [] else [s]
        | _, _ -> []
      and row_search =
        match i_opt with
        | Some i -> Track.split_name (attr_string entries.(i) row_attr)
        | _ -> []
      in
      if editable then
        Run_view.(edit_menu st (make_view st) cell_search row_search i_opt)
      else
        Run_view.(list_menu st (make_view st) cell_search row_search)
    )

  | `HeadMenu i_opt ->
    (* Right-click on header: header menu *)
    if lib.current <> None then
    (
      Library.error lib "";
      State.focus_library st tab;
      let current_attrs = Iarray.to_list (Iarray.map fst view.columns) in
      let unused_attrs = Data.diff_attrs all_attrs current_attrs in
(*
      let used_attrs = Data.diff_attrs current_attrs unused_attrs in
*)
      let i = Option.value i_opt ~default: (Iarray.length view.columns) in
      let removable_attrs = if i_opt = None then [] else [fst view.columns.$(i)] in
      Run_popup.header_menu st tab view kind i removable_attrs unused_attrs None
    )
  );

  if busy then
    spinner (Run_view.spin st);

  if geo.popup_shown <> None && Api.Mouse.is_down `Left && mode = `Table
  && Api.Window.is_fullscreen win then
  (
    (*
    match
      if mode = `Grid
      then grid_mouse grid_w tab
      else mouse cols tab
    with
    *)
    match st.popup.kind, mouse cols tab with
    | Some (`Zoom z), Some (Some i, _) when z <> Current ->
      (* Drag with active zoom popup: update cover *)
      Option.iter (fun z' ->
        Ui.nonmodal geo.ui "lib.view/drag-zoom";
        Run_popup.zoom st z';
      ) (zoom entries.(i));
    | _, _ -> ()
  )


let busy_artists = Table.make 0
let busy_albums = Table.make 0
let busy_tracks = Table.make 0

let no_dir = Data.make_dir "" None 0 (Library.make_views_none ())

let run_views (st : state) =
  let lib = st.library in
  let geo = st.geometry in

  let (module WindowUi) = Option.get st.layout in

  let have_dir = lib.current <> None in
  let dir = Option.value lib.current ~default: no_dir in
  let view = dir.view in

  let show_artists =
    have_dir && view.artists.shown <> None && geo.playlist_shown in
  let show_albums =
    have_dir && view.albums.shown <> None && geo.playlist_shown in
  let show_tracks =
    not have_dir || view.tracks.shown <> None || not geo.playlist_shown in
  geo.right_shown <- show_artists && show_albums;
  geo.lower_shown <- show_tracks && (show_artists || show_albums);

  (* Adjust dividers*)
  Geometry.apply_view_geo geo
    (dir.view.divider_width, dir.view.divider_height);

  (* Artists view *)
  if show_artists then
  (
    let playing_artist1, playing_artist2 =
      match st.control.current with
      | Some track ->
        Data.track_attr_string track `Artist,
        Data.track_attr_string track `AlbumArtist
      | None -> "", ""
    in

    let color_of (artist : Data.artist) =
      if artist.name = playing_artist1 || artist.name = playing_artist2 then
        `White
      else
        Ui.text_color geo.ui
    in

    run_view st WindowUi.Library.View.Left.view
      lib.artists busy_artists lib.albums
      Library.refresh_artists_is_busy Library.refresh_albums_tracks
      Library.reorder_artists view.artists view
      Artist Query.artist_attr_ex_string (Some `Artist) Data.artist_attrs `Artist
      (fun _ -> "") (fun _ -> "") color_of
      (fun lib -> lib.tracks.entries) (fun lib _ -> lib.tracks.entries)
      true false (fun _ -> None) Run_view.artists_view;
  );

  (* Albums view *)
  if show_albums then
  (
    let playing_path =
      match st.control.current with Some track -> track.path | None -> "" in

    let text_of album =
      let artist = Data.album_attr_string album `AlbumArtist in
      let title = Data.album_attr_string album `AlbumTitle in
      let year = Data.album_attr_string album `Year in
      artist ^ " - " ^ title ^ (if year = "" then "" else " (" ^ year ^ ")")
    in

    let color_of (album : Data.album) =
      if String.starts_with ~prefix: album.path playing_path then
        `White
      else
        Ui.text_color geo.ui
    in

    run_view st
      WindowUi.Library.View.(if geo.right_shown then Right.view else Left.view)
      lib.albums busy_albums busy_tracks
      Library.refresh_albums_is_busy Library.refresh_tracks
      Library.reorder_albums view.albums view
      Album Query.album_attr_ex_string None Data.album_attrs `AlbumName
      (fun (album : Data.album) -> album.path) text_of color_of
      (fun lib -> lib.tracks.entries) (fun lib _ -> lib.tracks.entries)
      true false (fun album -> Some (Popup.Album album)) Run_view.albums_view;

    (* Divider *)
    if geo.right_shown then
    (
      let left_width', _ =
        WindowUi.Library.View.Divider.right geo.left_width
          (Geometry.left_min_w geo) (Geometry.left_max_w geo)
      in
      (* Possible drag of divider: update pane width *)
      if left_width' <> geo.left_width then
      (
        geo.left_width <- left_width';
        let abs_width, _ = Geometry.abstract_view_geo geo in
        dir.view.divider_width <- abs_width;
        dir.view.custom <- true;
        Library.save_dir lib dir;
      )
    );
  );

  (* Tracks view *)
  if show_tracks then
  (
    let playing_path =
      match st.control.current with Some track -> track.path | None -> "" in

    let text_of track =
      let artist = Data.track_attr_string track `Artist in
      let title = Data.track_attr_string track `Title in
      let year = Data.track_attr_string track `Year in
      artist ^ " - " ^ title ^ (if year = "" then "" else " (" ^ year ^ ")")
    in

    let color_of (track : Data.track) =
      if (track.status = `Undet || track.status = `Predet)
      && Library.rescan_busy lib = None then
        Track.queue_update track;
      let c1, normal =
        match track.status with
        | `Det | `Predet ->
          if track.pos = -1 || Data.is_separator track || Library.has_track lib track then
            Ui.text_color geo.ui, true
          else
            Ui.warn_color geo.ui, false
        | `Undet -> Ui.semilit_color (Ui.text_color geo.ui), true
        | `Invalid -> Ui.warn_color geo.ui, false
        | `Absent -> Ui.error_color geo.ui, false
      in
      if track.path <> playing_path then c1 else
      if normal then `White else Api.Color.mix c1 `White
    in

    let prim_attr =
      if Library.current_is_playlist lib
      || Library.current_is_viewlist lib then `Pos else `FilePath
    in

    run_view st
      WindowUi.Library.View.(if geo.lower_shown then Lower.view else Left.view)
      lib.tracks busy_tracks busy_tracks
      Library.refresh_tracks_is_busy ignore
      Library.reorder_tracks view.tracks view
      Track Query.track_attr_ex_string (Some prim_attr) Data.track_attrs `Name
      (fun (track : Data.track) -> track.path) text_of color_of
      Library.selected (fun lib i -> [|lib.tracks.entries.(i)|])
      false (Library.current_is_plain_playlist lib)
      (fun track -> Some (Popup.Track track)) Run_view.tracks_view;

    (* Playlist file drag & drop *)
    Run_view.external_drop_on_tracks st;

    (* Divider *)
    if geo.lower_shown then
    (
      let upper_height', _ =
        WindowUi.Library.View.Divider.lower geo.upper_height
          (Geometry.upper_min_h geo) (Geometry.upper_max_h geo)
      in
      (* Possible drag of divider: update pane height *)
      if upper_height' <> geo.upper_height then
      (
        geo.upper_height <- upper_height';
        let _, abs_height = Geometry.abstract_view_geo geo in
        dir.view.divider_height <- abs_height;
        dir.view.custom <- true;
        Library.save_dir lib dir;
      )
    );
  )


(* Log pane *)

let run_log (st : state) =
  let lib = st.library in
  let geo = st.geometry in
  let log = Option.get lib.log in

  let (module WindowUi) = Option.get st.layout in
  let module LogUi = WindowUi.Library.Log in

  if geo.popup_shown = None then Table.deselect_all log.table;

  let pp_row i = log.table.entries.(i) in
  (match LogUi.table log.columns log.heading log.table pp_row with
  | `None | `Scroll | `Move _ | `Drag _ | `Drop | `Abort
  | `Reorder _ | `HeadMenu _ ->
    ()

  | `Click (Some i, _)  ->
    (* Click: ignore selection and handle click *)
    Table.deselect_all log.table;
    log.on_click log i;

  | `Select | `Click _ ->
    (* New selection: ignore *)
    Table.deselect_all log.table;

  | `Sort i ->
    (* Click on column header: reorder log accordingly *)
    if log.sortable then
    (
      Option.iter (fun (headers, sorting) ->
        let order' =
         match sorting with
           | [j, order] when i = j -> if order = `Asc then `Desc else `Asc
          | _ -> `Asc
        in
        log.heading <- Some (headers, [i, order']);
        let coeff = match order' with `Asc -> +1 | `Desc -> -1 in
        let cmp (_, x) (_, y) = coeff * compare x.$(i) y.$(i) in
        Array.stable_sort cmp log.table.entries;
      ) log.heading
    )

  | `Resize ws ->
    (* Column resizing: update column widths *)
    log.columns <-
      Iarray.mapi (fun i (_, align) -> ws.$(i), align) log.columns;

  | `Menu loc ->
    (* Right-click: run menu handler; ignore possible selection change *)
    Table.deselect_all log.table;
    log.on_menu log loc;
  )


(* Info pane *)

let run_browse_info (st : state) =
  let lib = st.library in
  let geo = st.geometry in

  let (module WindowUi) = Option.get st.layout in
  let module MessageUi = WindowUi.Library.Message in

  MessageUi.box ();
  let now = Unix.gettimeofday () in
  if lib.error <> "" && now -. lib.error_time < 10.0 then
    MessageUi.text (Ui.error_color geo.ui) `Regular true lib.error
  else if lib.current <> None then
  (
    let tr = Table.length lib.tracks in
    let al = Table.length lib.albums in
    let ar = Table.length lib.artists in
    let trs = Table.num_selected lib.tracks in
    let als = Table.num_selected lib.albums in
    let ars = Table.num_selected lib.artists in
    let sel n = if n = 0 then "" else string_of_int n ^ "/" in
    let plu n = if n = 1 then "" else "s" in
(*
    let count name m n shown =
      if shown then Some (fmt "%s%d %s%s" (sel m) n name (plu n)) else None in
    let counts =
      [ count "artist" ars ar artists;
        count "album" als al albums;
        count "track" trs tr tracks;
      ]
    in
    MessageUi.text (Ui.text_color geo.ui) `Regular true
      (String.concat ", " (List.filter_map Fun.id counts))
*)
    let count name m n = fmt "%s%d %s%s" (sel m) n name (plu n) in
    let counts = String.concat ", "
      [count "artist" ars ar; count "album" als al; count "track" trs tr] in
    MessageUi.text (Ui.text_color geo.ui) `Regular true counts
  )


let run_log_info (st : state) =
  let geo = st.geometry in
  let lib = st.library in
  let log = Option.get lib.log in

  let (module WindowUi) = Option.get st.layout in
  let module MessageUi = WindowUi.Library.Message in

  MessageUi.box ();
  MessageUi.text (Ui.text_color geo.ui) `Regular true log.info


(* Buttons *)

let run_browse_buttons (st : state) =
  let lib = st.library in

  let (module WindowUi) = Option.get st.layout in
  let module EditUi = WindowUi.Library.Edit in

  let active_if avail = if avail st then Some false else None in
(*
  let active_if2 avail1 avail2 =
    if avail1 st || avail2 st then Some false else None in
*)

  if EditUi.insert (active_if insert_avail) then
  (
    (* Click on Insert (Add) button: add directory or playlist *)
    insert st
  );

(*
  if EditUi.remove (active_if2 remove_avail remove_list_avail) then
*)
  if (remove_avail st || remove_list_avail st)
  && EditUi.(del lib.browser.focus || del_alt lib.browser.focus) then
  (
    (* Click on Remove (Del) button: remove directory or playlist *)
    let dir = Option.get (lib.current) in
    if Data.is_dir dir then
      remove st
    else if Data.is_playlist dir || Data.is_viewlist dir then
      remove_list st
  );

  if EditUi.create (active_if create_playlist_avail) then
  (
    (* Click on Create (New) button: create new playlist *)
    create_playlist st
  );

  if EditUi.view (active_if create_viewlist_avail) then
  (
    (* Click on View button: create new viewlist *)
    create_viewlist st
  );

  if EditUi.rescan (active_if rescan_one_avail) then
  (
    (* Click on Rescan (Scan) button: rescan directory, view, or files *)
    Option.iter (fun (dir : dir) ->
      if dir.view.tracks.shown <> None && Table.has_selection lib.tracks then
        Library.rescan_tracks lib `Thorough (Library.selected lib)
      else if
        dir.view.albums.shown <> None && Table.has_selection lib.artists ||
        dir.view.artists.shown <> None && Table.has_selection lib.albums ||
        lib.search.text <> ""
      then
        Library.rescan_tracks lib `Thorough lib.tracks.entries
      else
        Library.rescan_dirs lib `Thorough [|dir|]
    ) lib.current
  );

  let view =
    if st.playlist.table.focus
    then Run_view.playlist_view st
    else Run_view.tracks_view st
  in
  if EditUi.tag (active_if (Fun.flip Run_view.tag_avail view)) then
  (
    (* Click on Tag button: execute tagging program *)
    Run_view.tag_button st view;
  )


let run_log_buttons (st : state) =
  let lib = st.library in
  let log = Option.get lib.log in

  let (module WindowUi) = Option.get st.layout in
  let module LogUi = WindowUi.Library.Log in

  let ok = log.completed in
  let ok1 = LogUi.Button.ok (if ok then Some true else None) in
  let ok2 = LogUi.Button.ok (if ok then Some true else None) in
  let ok' = ok1 || ok2 in
  let cancel = LogUi.Button.cancel (Some false) in

  if cancel then log.cancel <- true;
  if ok <> ok' || cancel then Log.complete log


(* Runner *)

let run (st : state) =
  let lib = st.library in
  let geo = st.geometry in
  let win = Ui.window geo.ui in

  let (module WindowUi) = Option.get st.layout in
  let module LibraryUi = WindowUi.Library in

  (* Update after possible window resize *)
  geo.browser_width <-
    clamp (Geometry.browser_min_w geo) (Geometry.browser_max_w geo) geo.browser_width;
  geo.left_width <-
    clamp (Geometry.left_min_w geo) (Geometry.left_max_w geo) geo.left_width;
  geo.upper_height <-
    clamp (Geometry.upper_min_h geo) (Geometry.upper_max_h geo) geo.upper_height;

  (* Background rescanning *)
  Library.refresh_after_rescan lib;

  run_browser st;
  if lib.log = None then
  (
    run_browse_info st;
    run_browse_buttons st;
    run_views st;
  )
  else
  (
    run_log st;
    run_log_info st;
    run_log_buttons st;
  );

  (* Keys *)

  let focus = lib.tracks.entries <> [||] &&
    (lib.browser.focus || lib.artists.focus || lib.albums.focus) in

  if LibraryUi.Edit.copy focus then
  (
    (* Press of Copy key: write selected tracks to clipboard *)
    let s = Track.to_m3u lib.tracks.entries in
    Api.Clipboard.write win s;
  );

  (* Pane divider *)

  (* Possible drag of divider: update pane width *)
  let browser_width', _ =
    LibraryUi.Browser.divider geo.browser_width
      (Geometry.browser_min_w geo) (Geometry.browser_max_w geo)
  in
  geo.browser_width <- browser_width';
  Geometry.clamp_geo geo
