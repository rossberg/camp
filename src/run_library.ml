(* Library UI *)

open Audio_file

type state = State.t
type section = Library.section
type dir = Library.dir


(* Helpers *)

let refresh_delay = 9

let (.$()) = Iarray.get

let clamp = Geometry.clamp

let fmt = Printf.sprintf

module Map = Map.Make(String)


(* Commands *)

let iter_visible_sections (st : state) f =
  for i = 0 to st.geometry.library_split - 1 do
    f st.library.sections.(i)
  done


let error_flash (st : state) =
  let (module WindowUi) = Option.get st.layout in
  iter_visible_sections st (fun sec ->
    let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
    SectionUi.Browser.error_box ()
  )

let _ = Run_filesel.library_error_flash := error_flash  (* tie knot *)


let rescan_all_avail (st : state) _sec =
  st.library.root.children <> [||]

let rescan_all (st : state) (sec : section) mode =
  Option.iter (fun dir ->
    if Data.is_dir dir then Library.rescan_dirs st.library mode [|dir|]
  ) sec.current

let rescan_one_avail (st : state) (sec : section) =
  sec.current <> None && rescan_all_avail st sec

let rescan_one (st : state) (sec : section) mode =
  Option.iter (fun dir ->
    if Data.is_dir dir then Library.rescan_dirs st.library mode [|dir|]
  ) sec.current

let insert_avail (st : state) _sec =
  not st.geometry.filesel_shown

let insert (st : state) (sec : section) =
  Run_filesel.filesel st `Dir `Read "" "" (fun path ->
    let roots = st.library.root.children in
    if
      not (Library.insert_roots st.library (Some sec) [path]
        (Iarray.length roots))
    then
      error_flash st;
    State.focus_library st sec.browser;
  )

let rename_avail (st : state) (sec : section) i_opt =
  Option.exists (fun (dir : dir) ->
    not (Data.is_all sec.browser.entries.(sec.index))
  ) sec.current

let rename (st : state) (sec : section) i_opt =
  Option.iter (fun i ->
    if i > 0 then
    (
      let dir = sec.browser.entries.(i) in
      State.defocus_all st;
      Edit.focus st.library.rename;
      Edit.set st.library.rename dir.name;
      Ui.modal st.geometry.ui "lib.rename";
      Library.start_rename st.library sec i;
    )
  ) i_opt


let reverse_avail _st (sec : section) =
  Option.exists (fun (dir : dir) ->
    not dir.observer.(sec.index).folded && Iarray.length dir.children > 1
  ) sec.current

let reverse _st (sec : section) =
  Option.iter (fun (dir : dir) ->
    Library.reverse_dir sec dir
  ) sec.current


let remove_avail _st (sec : section) =
  Library.current_is_root sec

let remove (st : state) (sec : section) =
  Option.iter (fun (dir : dir) ->
    if not (Library.remove_roots st.library (Some sec) [dir.path]) then
      error_flash st
  ) sec.current

let remove_list_avail _st (sec : section) =
  Library.current_is_playlist sec || Library.current_is_viewlist sec

let remove_list (st : state) (sec : section) =
  Option.iter (fun (dir : dir) ->
    if Data.is_playlist dir && dir.tracks <> [||] then
    (
      Library.error st.library (Some sec) "Playlist is not empty";
      error_flash st;
    )
    else
    (
      assert (Data.is_playlist dir || Data.is_viewlist dir);
      (try File.delete dir.path with Sys_error msg ->
        Library.error st.library (Some sec)
          ("Error deleting file " ^ dir.path ^ ", " ^ msg);
        error_flash st;
      );
      if not (Library.remove_dir sec dir.path) then
        error_flash st
      else
        Library.refresh_artists_albums_tracks sec
    )
  ) sec.current


let create_list (st : state) (sec : section) ext s views_opt path =
  (match Library.find_dir st.library File.(dir path // "") with
  | None ->
    Library.error st.library (Some sec)
      ("Error creating file " ^ path ^ ", path is outside library");
    error_flash st;
  | Some parent ->
    let path =
      if String.lowercase_ascii (File.extension path) = ext
      then path
      else path ^ ext
    in
    File.save `Bin path s;
    match Library.insert_dir sec path with
    | None -> raise (Sys_error "library is out of sync")
    | Some dir ->
      Library.fold_dir sec parent false;
      Option.iter (fun views ->
        Array.iter (fun obs -> obs.Library.views <- views) dir.observer
      ) views_opt;
      if views_opt = None then Library.clear_search sec;
      State.focus_library st sec.browser;
      Option.iter (Library.select_dir sec)
        (Array.find_index ((==) dir) sec.browser.entries)
  );
  State.focus_table st sec.tracks

let create_playlist_avail _st (sec : section) =
  Library.current_is_dir sec && not (Library.current_is_all sec)

let create_playlist (st : state) (sec : section) =
  Option.iter (fun (dir : dir) ->
    let path = if Data.is_dir dir then dir.path else File.dir dir.path in
    Run_filesel.filesel st `File `Write path ".m3u"
      (create_list st sec ".m3u" "" None);
  ) sec.current

let create_viewlist_avail _st (sec : section) =
  sec.tracks.entries <> [||] &&
  ( sec.search.text <> "" ||
    Table.num_selected sec.artists > 0 ||
    Table.num_selected sec.albums > 0 )

let create_viewlist (st : state) (sec : section) =
  Option.iter (fun (dir : dir) ->
    let query = Library.make_viewlist sec dir in
    let views = Library.clone_views dir.observer.(sec.index).views in
    let path = if Data.is_dir dir then dir.path else File.dir dir.path in
    Run_filesel.filesel st `File `Write path ".m3v"
      (create_list st sec ".m3v" query (Some views));
  ) sec.current


let search_section (st : state) (sec : section) =
  if st.geometry.library_split = 1 && st.geometry.log_shown <> None then
    Run_view.library_split_at st 1;
  if st.geometry.log_shown <> Some sec.index then
    sec
  else
    st.library.sections.(if st.geometry.log_shown = Some 0 then 1 else 0)

let search_avail _st _sec =
  true

let search (st : state) (sec : section) =
  let sec' = search_section st sec in
  State.focus_edit st sec'.search


let copy_view_avail _st (sec : section) =
  sec.current <> None

let copy_view (st : state) (sec : section) =
  Library.copy_views sec;
  State.save st

let paste_view_avail (st : state) (sec : section) =
  sec.current <> None && st.library.views_clip <> None

let paste_view _st (sec : section) =
  Library.paste_views sec

let propagate_view_avail _st (sec : section) =
  sec.current <> None &&
  Iarray.length (Option.get sec.current).children > 0

let propagate_view _st (sec : section) =
  Library.propagate_views sec true

(*
let inherit_view_avail (st : state) = propagate_view_avail st
let inherit_view (st : state) =
  Library.propagate_views st.library true

let disinherit_view_avail (st : state) = propagate_view_avail st
let disinherit_view (st : state) =
  Library.inherit_views st.library false
*)

(*
let copy_view (st : state) (parent : dir) =
  Option.iter (fun (current : dir) ->
    if parent != current then
    (
      Library.update_views parent.observer current.observer;
      Library.touch_views parent.observer;
      Library.save_dir st.library parent;
    );
    Iarray.iter (fun child ->
      Data.iter_dir (fun dir ->
        Library.update_views child.observer parent.observer;
        dir.observer.custom <- 0.0;
        Library.save_dir st.library dir;
      ) child;
      Library.touch_views child.observer;
    ) parent.children
  ) st.library.current
*)


let playlists_avail (st : state) (sec : section) =
  st.geometry.log_shown = None &&
  match sec.current with
  | None -> false
  | Some dir -> Data.exists_dir Data.is_playlist dir

let playlists_modify f g (st : state) (sec : section) dir_opt =
  Option.iter (fun dir ->
    if Option.exists ((==) dir) sec.current
    && Library.current_is_plain_playlist sec then
      g st (Run_view.tracks_view st sec) true
    else
      f st (Some sec) dir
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


(* Browser *)

let run_browser (st : state) (sec : section) =
  let lib = st.library in
  let geo = st.geometry in
  let win = Ui.window geo.ui in

  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
  let module BrowserUi = SectionUi.Browser in

  let browser = sec.browser in
  let entries = browser.entries in  (* could change concurrently *)

  if Library.rescan_busy lib <> None && Run_view.spin_changed st then
    Table.dirty browser;   (* to draw spinner *)

  let playing_path =
    match st.control.current with Some track -> track.path | None -> "" in
  let pp_entry i =
    let dir = entries.(i) in
    let views = dir.observer.(sec.index) in
    let spinning =
      match Library.rescan_busy lib with
      | None -> false
      | Some path ->
        path = dir.path ||
        views.folded && String.starts_with ~prefix: dir.path path
    in
    let spin = if not spinning then "" else " " ^ Run_view.spin st
    and folded = if dir.children = [||] then None else Some views.folded
    and c =
      if dir.path = File.(dir playing_path // "")
      || views.folded && String.starts_with ~prefix: dir.path playing_path
      then `White
      else Ui.text_color geo.ui
    in dir.nest, folded, c, dir.name ^ spin
  in

  let dir = Library.selected_dir sec in
  let active = geo.log_shown <> Some sec.index in
  (match BrowserUi.table browser pp_entry active with
  | `None | `Scroll | `Move _ | `Abort -> ()

  | `Select ->
    (* TODO: allow multiple selections *)
    Library.error lib (Some sec) "";
    State.focus_library st browser;
    if Library.selected_dir sec <> dir then
    (
      (match Library.selected_dir sec with
      | None -> Library.deselect_dir sec
      | Some i -> Library.select_dir sec i  (* do bureaucracy *)
      );
      (*Library.deselect_all lib;*)
      Library.refresh_artists_albums_tracks sec;
    );

  | `Fold i ->
    (* Click on triangle: fold/unfold entry *)
    Library.error lib (Some sec) "";
    let dir = browser.entries.(i) in
    Library.fold_dir sec dir (not dir.observer.(sec.index).folded);

  | `Click (Some i, _) ->
    Library.error lib (Some sec) "";
    if Api.Mouse.is_pressed `Left then State.focus_library st browser;
    if Library.selected_dir sec <> dir then
    (
      (* Click on different dir name: switch view *)
      (match Library.selected_dir sec with
      | None -> Library.deselect_dir sec
      | Some i -> Library.select_dir sec i  (* do bureaucracy *)
      );
      (*if st.playlist.table.focus then Library.deselect_all lib;  (* can this happen? *)*)
      Library.refresh_artists_albums_tracks sec;
    );
    if Api.Mouse.is_pressed `Left && Api.Key.are_modifiers_down [`Shift] then
    (
      (* Shift-Click on dir name: rename *)
      rename st sec (Some i)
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
          Run_view.queue_on_playlist st sec.tracks.entries
            (if triple then `Replace else `Jump)
        else if is_sel && not triple then
          Run_view.queue_on_playlist st sec.tracks.entries
            `Queue
      in
      let n_artists = Table.num_selected sec.artists in
      let n_albums = Table.num_selected sec.albums in
      if n_artists <> 0 && n_artists <> Table.length sec.artists
      || n_albums <> 0 && n_albums <> Table.length sec.albums then
      (
        Table.deselect_all sec.artists;   (* deactivate inner filters *)
        Table.deselect_all sec.albums;
        Library.refresh_albums_tracks sec ~after: run;  (* could be slow... *)
      )
      else if cmd then
        Library.refresh_tracks sec ~after: run  (* could be slow... *)
      else
        run ()
    )

  | `Click (None, _) ->
    (* Click into empty space: deselect everything *)
    Library.error lib (Some sec) "";
    Library.deselect_dir sec;
    if Api.Mouse.is_pressed `Left then State.focus_library st browser;

  | `Drag (_, motion, traj) ->
    (* Drag: adjust cursor *)
    if Api.Key.are_modifiers_down [] then
    (
      (* State.focus_library browser st; *)  (* don't steal after double-click! *)
      if sec.tracks.entries <> [||] then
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
        | (Some i, _) when Library.selected_dir sec <> Some i ->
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
              iter_visible_sections st (Run_view.drag_on_browser st);
            )
          ) (Library.selected_dir sec)
        | _ -> ()
      ) (BrowserUi.mouse [||] browser)
    )

  | `Drop ->
    (* Drop originating from browser *)
    if Api.Key.are_modifiers_down [] then
    (
      (* Drop onto playlist: send directory contents to playlist *)
      let tracks = sec.tracks.entries in
      Run_view.drop_on_playlist st tracks;

      (* Intra-browser drop *)
      Option.iter (function
        | (Some i, _) when Library.selected_dir sec <> Some i ->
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
              Library.move_dir sec parent pos
                (if pos' > pos then pos' - 1 else pos');
            )
            else
            (
              (* Drop on other browser entry *)
              iter_visible_sections st
                (fun sec -> Run_view.drop_on_browser st sec tracks);
            )
          ) (Library.selected_dir sec)
        | _ -> ()
      ) (BrowserUi.mouse [||] browser)
    )

  | `Menu _ ->
    (* Right-click on browser: context menu *)
    Library.error lib (Some sec) "";
    State.focus_library st browser;
    if Library.selected_dir sec <> dir then
    (
      (* Click on different dir name: switch view *)
      (match Library.selected_dir sec with
      | None -> Library.deselect_dir sec
      | Some i -> Library.select_dir sec i  (* do bureaucracy *)
      );
      (*Library.deselect_all lib;*)
      Library.refresh_artists_albums_tracks sec;
    );
    let c = Ui.text_color geo.ui in
    let all, quant =
      if sec.current = None then true, " All" else false, "" in
    let pls =
      if sec.current = None || Library.current_is_playlist sec then "" else "s" in

(*
    let _templ =
      if Library.(current_is_playlist sec || current_is_viewlist sec) then
        "Playlists"
      else if Library.current_is_album sec then
        "Album Folders"
      else
        "Folders"
    in
*)
    let split_menu : _ iarray =
      if Library.max_sections = 1 then [||] else
      if Library.max_sections = 2 then
      [|
        if geo.library_split = 1 then
          `Entry (c, "Split Browser", Layout.KeyBind.na, true),
            (fun () ->
              Run_view.library_split_at st
                (if geo.log_shown = None then 1 else 0)
            )
        else
          `Entry (c, "Close Browser", Layout.KeyBind.na, 
            geo.log_shown <> Some sec.index),
            (fun () -> Run_view.library_join_at st sec.index);
      |]
      else
      [|
        `Entry (c, "Split Browser", Layout.KeyBind.na,
          geo.library_split < Library.max_sections),
          (fun () ->
            Run_view.library_split_at st
              (sec.index + if geo.log_shown = None then 1 else 0)
          );
        `Entry (c, "Close Browser", Layout.KeyBind.na,
          geo.library_split > 1 && geo.log_shown <> Some sec.index),
          (fun () -> Run_view.library_join_at st sec.index);
      |]
    in
    if geo.log_shown = Some sec.index then
      Run_popup.command_menu st split_menu
    else
    Run_popup.command_menu st (Iarray.concat [
      [|
        `Entry (c, "Rescan" ^ quant ^ " Quick", Layout.KeyBind.rescan,
          (if all then rescan_all_avail else rescan_one_avail) st sec),
          (fun () -> (if all then rescan_all else rescan_one) st sec `Quick);
        `Entry (c, "Rescan" ^ quant ^ " Thorough", Layout.KeyBind.rescan2,
          (if all then rescan_all_avail else rescan_one_avail) st sec),
          (fun () -> (if all then rescan_all else rescan_one) st sec `Thorough);
        `Separator, ignore;
        `Entry (c, "Add Root...", Layout.KeyBind.add_dir,
          insert_avail st sec),
          (fun () -> insert st sec);
        `Entry (c, "Remove Root", Layout.KeyBind.del_dir,
          remove_avail st sec),
          (fun () -> remove st sec);
        `Separator, ignore;
        `Entry (c, "Create Playlist...", Layout.KeyBind.new_dir,
          create_playlist_avail st sec),
          (fun () -> create_playlist st sec);
        `Entry (c, "Create Viewlist...", Layout.KeyBind.view_dir,
          create_viewlist_avail st sec),
          (fun () -> create_playlist st sec);
        `Entry (c, "Rename", Layout.KeyBind.name_dir,
          rename_avail st sec (Library.selected_dir sec)),
          (fun () -> rename st sec (Library.selected_dir sec));
        `Entry (c, "Remove " ^
          (if Library.current_is_viewlist sec then "Viewlist" else "Playlist"),
          Layout.KeyBind.del_dir, remove_list_avail st sec),
          (fun () -> remove_list st sec);
        `Entry (c, "Reverse Subfolders", Layout.KeyBind.rev_dir,
          reverse_avail st sec),
          (fun () -> reverse st sec);
        `Separator, ignore;
        `Entry (c, "Repair Playlist" ^ pls ^ "...", Layout.KeyBind.repair_dir,
          repair_playlist_avail st sec),
          (fun () -> repair_playlist st sec sec.current);
        `Entry (c, "Turn Playlist" ^ pls ^ " Absolute...", Layout.KeyBind.na,
          absolute_playlist_avail st sec),
          (fun () -> absolute_playlist st sec sec.current);
        `Entry (c, "Turn Playlist" ^ pls ^ " Relative...", Layout.KeyBind.na,
          relative_playlist_avail st sec),
          (fun () -> relative_playlist st sec sec.current);
      |];
      if not (Sys.win32 || Sys.cygwin) then [||] else
      [|
        `Entry (c, "Turn Playlist" ^ pls ^ " Driveless...", Layout.KeyBind.na,
          driveless_playlist_avail st sec),
          (fun () -> driveless_playlist st sec sec.current);
        `Entry (c, "Turn Playlist" ^ pls ^ " Portable...", Layout.KeyBind.na,
          portable_playlist_avail st sec),
          (fun () -> portable_playlist st sec sec.current);
      |];
      [|
        `Separator, ignore;
        `Entry (c, "Search...", Layout.KeyBind.search,
          search_avail st sec),
          (fun () -> search st sec);
      |];
      if sec.current = None then [||] else
      [|
        `Separator, ignore;
        `Entry (c, "Copy View", Layout.KeyBind.na,
          copy_view_avail st sec),
          (fun () -> copy_view st sec);
        `Entry (c, "Paste View", Layout.KeyBind.na,
          paste_view_avail st sec),
          (fun () -> paste_view st sec);
        `Entry (c, "Apply View to All Subfolders", Layout.KeyBind.na,
          propagate_view_avail st sec),
          (fun () -> propagate_view st sec);
      |];
(*
      Iarray.map (fun (parent : dir) ->
        let target = if parent.parent = None then "" else " Subfolders of " ^ parent.name in
        `Entry (c, "Apply View to All" ^ target, Layout.KeyBind.na, propagate_view_avail st parent),
          (fun () -> propagate_view st parent);
      ) (Iarray.of_list (current :: Library.find_parents lib current));
*)
      if split_menu = [||] then [||] else
      [|
        `Separator, ignore;
      |];
      split_menu;
    ])
  );

  let entries = browser.entries in  (* might have changed from un/folding *)

  (* Browser entry renaming *)
  let rename_had_focus = lib.rename.focus in
  Option.iter (fun (sec', i) ->
    if sec' = sec then
    (
      Ui.nonmodal geo.ui "lib.browser/rename";
      let dir = entries.(i) in
      let folded =
        if dir.children = [||] then None else
        Some dir.observer.(sec.index).folded
      in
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
      || Api.Mouse.is_pressed `Left && not (Ui.mouse_over geo.ui area) then
      (
        Library.end_rename lib (dir.name <> lib.rename.text);
        dir.name <- lib.rename.text;
        Edit.defocus lib.rename;
        State.focus_table st browser;
      )
      else
        Ui.modal geo.ui "lib.browser/rename"
    )
  ) lib.renaming;

  (* Keys *)
  if BrowserUi.Key.rename (browser.focus && not rename_had_focus) then
  (
    (* Return or Enter key pressed: rename dir *)
    Library.error lib (Some sec) "";
    if not (Library.current_is_all sec) then
      rename st sec (Library.selected_dir sec)
  );

  if BrowserUi.Key.fold (browser.focus && active) then
  (
    (* Space key pressed: fold/unfold dir *)
    Library.error lib (Some sec) "";
    if not (Library.current_is_all sec) then
      Option.iter (fun (dir : dir) ->
        Library.fold_dir sec dir (not dir.observer.(sec.index).folded)
      ) sec.current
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
      if not (Library.insert_roots lib (Some sec) dropped pos) then
        error_flash st;
    ) (BrowserUi.mouse [||] browser)
  );

  (* Scanning indicator *)
  if SectionUi.Scan.shown then
  (
    SectionUi.Scan.label ();
    SectionUi.Scan.indicator (Library.rescan_busy lib <> None);
    if SectionUi.Scan.button () then
    (
      let shift = Api.Key.is_modifier_down `Shift in
      if shift then
        (* Scanning indicator shift-clicked: purge cached covers *)
        Library.purge_covers lib;

      if Library.rescan_busy lib = None then
      (
        (* Inactive scanning indicator clicked: rescan *)
        Library.error lib (Some sec) "";
        let mode = if shift then `Thorough else `Quick in
        match Library.selected_dir sec with
        | None -> Library.rescan_root lib mode
        | Some i ->
          let dir = entries.(i) in
          if Data.is_dir dir then Library.rescan_dirs lib mode [|dir|]
      )
    )
  );

  (* Browse modes *)
  if SectionUi.Toggle.shown then
  (
    let have_dir = active && sec.current <> None in
    let default =
      if Array.length entries > 0 then entries.(0) else
      Data.make_dir "" None 0 (Library.make_observers true (Library.make_views ()))
    in
    let dir = Option.value sec.current ~default in
    let views = dir.observer.(sec.index).views in
    let cycle_shown = function
      | None -> Some `Table
      | Some `Table -> Some `Grid
      | Some `Grid -> None
    in

    let nothing_shown (views : Library.views) =
      views.artists.shown = None &&
      views.albums.shown = None &&
      views.tracks.shown = None
    in

    let artists = have_dir && views.artists.shown <> None in
    SectionUi.Toggle.Artists.label ();
    SectionUi.Toggle.Artists.indicator artists;
    let artists' =
      SectionUi.Toggle.Artists.button (if have_dir then Some artists else None) in
    if have_dir && artists' <> artists then
    (
      (* Click on Artists button: toggle artist pane *)
      Library.error lib (Some sec) "";
      views.artists.shown <- if artists' then Some `Table else None;
      Library.touch_views views;
      if nothing_shown views then
        views.artists.shown <- Some `Table;
      if views.artists.shown = None && Table.has_selection sec.artists then
      (
        Table.deselect_all sec.artists;
        Library.refresh_albums_tracks sec;
      );
      Library.save_dir sec dir;
    );

    let albums = have_dir && views.albums.shown <> None in
    SectionUi.Toggle.Albums.label ();
    SectionUi.Toggle.Albums.indicator1 (albums && views.albums.shown = Some `Table);
    SectionUi.Toggle.Albums.indicator2 (albums && views.albums.shown = Some `Grid);
    let albums' =
      SectionUi.Toggle.Albums.button (if have_dir then Some albums else None) in
    if have_dir && albums' <> albums then
    (
      (* Click on Albums button: toggle artist pane *)
      Library.error lib (Some sec) "";
      views.albums.shown <- cycle_shown views.albums.shown;
      Library.touch_views views;
      if nothing_shown views then
        views.albums.shown <- Some `Table;
      if views.albums.shown = None && Table.has_selection sec.albums then
      (
        Table.deselect_all sec.albums;
        Library.refresh_tracks sec;
      );
      Library.save_dir sec dir;
    );

    let tracks = have_dir && views.tracks.shown <> None in
    SectionUi.Toggle.Tracks.label ();
    SectionUi.Toggle.Tracks.indicator1 (tracks && views.tracks.shown = Some `Table);
    SectionUi.Toggle.Tracks.indicator2 (tracks && views.tracks.shown = Some `Grid);
    let tracks' =
      SectionUi.Toggle.Tracks.button (if have_dir then Some tracks else None) in
    if have_dir && tracks' <> tracks then
    (
      (* Click on Tracks button: toggle artist pane *)
      Library.error lib (Some sec) "";
      views.tracks.shown <- cycle_shown views.tracks.shown;
      Library.touch_views views;
      if nothing_shown views then
        views.tracks.shown <- Some `Table;
      if views.tracks.shown = None && Table.has_selection sec.tracks then
      (
        Table.deselect_all sec.tracks;
      );
      Library.save_dir sec dir;
    )
  );

  (* Search *)
  if SectionUi.Search.shown then
  (
    SectionUi.Search.label ();

    if SectionUi.Search.key () then
    (
      (* Search button pressed: focus search *)
      Library.error lib (Some sec)"";
      Library.focus_search sec;
    )
    else if SectionUi.Search.button () then
    (
      (* Click on Search label: clear and focus search *)
      Library.error lib (Some sec) "";
      Library.clear_search sec;
      State.focus_edit st sec.search;
    );

    let search = sec.search.text in
    let erroneous = search <> "" && sec.query = Some Query.empty_query in
    let c = Ui.(if erroneous then error_color else text_color) geo.ui in
    let _ = SectionUi.Search.edit c sec.search in
    if sec.search.focus then
    (
      (* Have or gained focus: make sure it's consistent *)
      State.focus_edit st sec.search;
    );
    if sec.search.text <> search then
    (
      (* Changed search text: update search in dir *)
      Library.error lib (Some sec) "";
      Library.refresh_search sec;
    );

    if SectionUi.Search.context () then
    (
      Library.error lib (Some sec) "";
      let rec nub = function
        | [] -> []
        | x::xs -> x :: nub (List.filter ((<>) x) xs)
      in
      let c = Ui.text_color geo.ui in
      let history = Edit.history sec.search in
      let history' = nub history in
      Run_popup.command_menu st ([
        `Entry (c, "Clear Search", Layout.KeyBind.clear_search,
          sec.search.text <> ""),
          (fun () -> Library.clear_search sec; State.focus_edit st sec.search);
        `Entry (c, "Clear Search History", Layout.KeyBind.clear_history,
          history <> []),
          (fun () ->
            Library.clear_search sec;
            Edit.clear_history sec.search;
            State.focus_edit st sec.search;
          );
      ] @ (
        if history = [] then [] else [`Separator, ignore]
      ) @ List.map (fun s ->
        `Entry (c, "Search for " ^ s, Layout.KeyBind.na, true),
          (fun () -> Library.set_search sec s; State.focus_edit st sec.search)
      ) history' |> Iarray.of_list)
    )
  )


(* Views *)

let convert_sorting columns sorting =
  let index attr = Iarray.find_index (fun (a, _) -> a = attr) columns in
  List.filter_map (fun (attr, order) ->
    match index attr with
    | Some i -> Some (i, order)
    | None -> None
  ) sorting


let run_view (st : state) (sec : section)
    layout
    (tab : _ Table.t) busy_tab dep_tab
    refresh_is_busy refresh_deps reorder
    (view : [< Data.any_attr_ex] Library.view) (views : Library.views)
    kind attr_string prim_attr all_attrs row_attr
    path_of text_of color_of
    selected_tracks clicked_tracks
    is_filter editable zoom make_view =
  let lib = st.library in
  let geo = st.geometry in
  let win = Ui.window geo.ui in

  let area, table, grid, mouse, _grid_mouse, spinner = layout () in

  let busy = refresh_is_busy sec in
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
    Library.error lib (Some sec) "";
    State.focus_library st tab;
    refresh_deps sec;

  | `Sort i ->
    (* Click on column header: reorder view accordingly *)
    Library.error lib (Some sec) "";
    let attr = fst view.columns.$(i) in
    let k =
      Bool.to_int (Api.Key.is_modifier_down `Shift) +
      Bool.to_int (Api.Key.is_modifier_down `Alt) * 2 +
      Bool.to_int (Api.Key.is_modifier_down `Command) * (-4)
    in
    view.sorting <- Data.insert_sorting prim_attr attr k 4 view.sorting;
    Library.touch_views views;
    Option.iter (Library.save_dir sec) sec.current;
    reorder sec;

  | `Resize ([|h|] : _ iarray) when mode = `Grid ->
    (* Grid resizing: update grid size *)
    Library.error lib (Some sec) "";
    geo.grid <- h;

  | `Resize ws ->
    (* Column resizing: update column widths *)
    Library.error lib (Some sec) "";
    view.columns <-
      Iarray.mapi (fun i (attr, _) -> attr, ws.$(i)) view.columns;
    Library.touch_views views;
    Option.iter (Library.save_dir sec) sec.current;

  | `Reorder perm ->
    (* Column reordering: update columns *)
    Library.error lib (Some sec) "";
    view.columns <- Data.permute perm view.columns;
    Library.touch_views views;
    Option.iter (Library.save_dir sec) sec.current;

  | `Click loc when Api.Mouse.(is_pressed `Left &&
      (is_double_click `Left || is_triple_click `Left)) ->
    (* Double/triple-click on entry: send tracks to playlist *)
    Library.error lib (Some sec) "";
    Option.iter (fun i ->
      let triple = Api.Mouse.is_triple_click `Left in
      let cmd = Api.Key.is_modifier_down `Command in
      let is_sel = Table.is_selected tab i in
      let clicked_tracks = if is_sel then [||] else clicked_tracks sec i in
      let run () =
        (* May be asynchronous; pre-compute all but selected_tracks *)
        if not cmd then
          Run_view.queue_on_playlist st (selected_tracks sec)
            (if triple then `Replace else `Jump)
        else if not triple then
          let tracks = if is_sel then selected_tracks sec else clicked_tracks in
          Run_view.queue_on_playlist st tracks `Queue
      in
      let n = Table.num_selected dep_tab in
      let part_sel = n <> 0 && n <> Table.length dep_tab in
      if part_sel then Table.deselect_all dep_tab;  (* deactivate inner filter *)
      if is_filter && (part_sel || cmd) then
        Library.refresh_tracks sec ~after: run  (* could be slow... *)
      else
        run ()
    ) (fst loc)

  | `Click loc ->
    (* Single-click: grab focus, update filter *)
    Library.error lib (Some sec) "";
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
      refresh_deps sec;

  | `Move delta ->
    (* Cmd-cursor movement: move selection *)
    Library.error lib (Some sec) "";
    if editable then
      Library.move_selected sec delta;

  | `Drag (delta, motion, traj) ->
    (* Drag: adjust cursor *)
    if Api.Key.are_modifiers_down [] then
    (
      (* State.focus_library tab st; *)  (* don't steal after double-click! *)
      if Table.num_selected tab > 0 && sec.tracks.entries <> [||] then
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
          Run_view.drag_on_library st;
        );

        if editable then
        (
          (* Invariant as for playlist view *)
          if motion = `Moving then
          (
            (* Start of drag & drop: remember original configuration *)
            Table.push_undo sec.tracks;
          );
          (match traj with
          | `Outward ->
            (* Leaving area: snap back to original state *)
            Library.undo sec;
            Library.save_playlist sec;
          | `Inward ->
            (* Reentering area: restore updated state *)
            Library.redo sec
          | `Inside | `Outside -> ()
          );

          (* Positional movement *)
          if delta <> 0 then
          (
            match traj with
            | `Inside | `Inward ->
              Library.move_selected sec delta;
              (* Erase intermediate new state *)
              Table.drop_undo sec.tracks;
            | `Outside | `Outward -> ()  (* ignore *)
          );
        )
        else if not outside && delta <> 0 then
          Run_view.drag_on_tracks_error st sec
      )
    );

  | `Drop ->
    if Api.Key.are_modifiers_down [] then
    (
      if Ui.mouse_over geo.ui area then
      (
        (* Dropping inside own view: drop aux undo if no change *)
        if editable then
          Table.clean_undo sec.tracks
      )
      else
      (
        (* Drag & drop originating from current view *)

        (* Dropping outside own view: drop aux redo for new state *)
        if editable then
          Table.drop_redo sec.tracks;

        (* Drag & drop onto playlist or browser: send tracks to playlist *)
        let tracks = selected_tracks sec in
        Run_view.drop_on_playlist st tracks;
        Run_view.drop_on_library st tracks;
      )
    )

  | `Abort ->
    if Api.Key.are_modifiers_down [] && editable then
    (
      if Ui.mouse_over geo.ui area then
      (
        (* Aborting inside own view: snap back to original state *)
        Library.undo sec;
        Library.save_playlist sec;
      )
      else
      (
        (* Aborting outside own view: drop aux redo for new state *)
        Table.drop_redo sec.tracks;
      )
    )

  | `Menu (i_opt, j_opt) ->
    (* Right-click on content: context menu *)
    if sec.current <> None then
    (
      Library.error lib (Some sec) "";
      State.focus_library st tab;
      if not (Table.IntSet.equal tab.selected old_selected) then
        refresh_deps sec;
      let cell_search =
        match i_opt, j_opt with
        | Some i, Some j ->
          let s = attr_string entries.(i) (fst view.columns.$(j)) in
          if s = "" then [] else [s]
        | _, _ -> []
      and row_search =
        match i_opt with
        | Some i -> Data.fields_of_name (attr_string entries.(i) row_attr)
        | _ -> []
      in
      if editable then
        Run_view.(edit_menu st (make_view st sec) cell_search row_search i_opt)
      else
        Run_view.(list_menu st (make_view st sec) cell_search row_search)
    )

  | `HeadMenu i_opt ->
    (* Right-click on header: header menu *)
    if sec.current <> None then
    (
      Library.error lib (Some sec) "";
      State.focus_library st tab;
      let current_attrs = Iarray.to_list (Iarray.map fst view.columns) in
      let unused_attrs = Data.diff_attrs all_attrs current_attrs in
(*
      let used_attrs = Data.diff_attrs current_attrs unused_attrs in
*)
      let i = Option.value i_opt ~default: (Iarray.length view.columns) in
      let removable_attrs = if i_opt = None then [] else [fst view.columns.$(i)] in
      Run_popup.header_menu st (Some sec) tab view kind i
        removable_attrs unused_attrs None
    )
  );

  if busy then
    spinner (Run_view.spin st);

  if geo.popup_shown <> None && Api.Mouse.is_down `Left && mode = `Table then
  (
    (*
    let mouse =
      Ui.except_modal geo.ui "lib.view/drag-mouse" (fun () ->
        if mode = `Grid
        then grid_mouse grid_w tab
        else mouse cols tab
      )
    in
    *)
    let mouse =
      Ui.except_modal geo.ui "lib.view/drag-mouse" (fun () -> mouse cols tab) in
    match st.popup.kind, mouse with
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

let no_dir = ref None
let no_dir (st : state) =
  match !no_dir with
  | Some dir -> dir
  | None ->
    let obs = Library.make_observers true (Library.make_views_none ()) in
    let dir = Data.make_dir "" None 0 obs in
    no_dir := Some dir;
    dir

let adjust_views (st : state) (sec : section) =
  let geo = st.geometry in

  let have_dir = sec.current <> None in
  let dir = Option.value sec.current ~default: (no_dir st) in
  let views = dir.observer.(sec.index).views in

  let show_artists = have_dir && views.artists.shown <> None in
  let show_albums = have_dir && views.albums.shown <> None in
  let show_tracks = not have_dir || views.tracks.shown <> None in
  geo.right_shown.(sec.index) <- show_artists && show_albums;
  geo.lower_shown.(sec.index) <- show_tracks && (show_artists || show_albums);

  Geometry.apply_view_geo geo sec.index
    (views.divider_width, views.divider_height)

let adjust st =
  iter_visible_sections st (adjust_views st)


let run_views (st : state) (sec : section) =
  let lib = st.library in
  let geo = st.geometry in

  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(sec.index) in

  let have_dir = sec.current <> None in
  let dir = Option.value sec.current ~default: (no_dir st) in
  let views = dir.observer.(sec.index).views in

  let show_artists = have_dir && views.artists.shown <> None in
  let show_albums = have_dir && views.albums.shown <> None in
  let show_tracks = not have_dir || views.tracks.shown <> None in

(*
  (* Adjust dividers *)
  geo.right_shown.(sec.index) <- show_artists && show_albums;
  geo.lower_shown.(sec.index) <- show_tracks && (show_artists || show_albums);
  Geometry.apply_view_geo geo sec.index
    (views.divider_width, views.divider_height);
*)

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

    run_view st sec SectionUi.View.Left.view
      sec.artists busy_artists sec.albums
      Library.refresh_artists_is_busy Library.refresh_albums_tracks
      Library.reorder_artists views.artists views
      Artist Query.artist_attr_ex_string (Some `Artist) Data.artist_attrs `Artist
      (fun _ -> "") (fun _ -> "") color_of
      (fun lib -> sec.tracks.entries) (fun lib _ -> sec.tracks.entries)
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

    run_view st sec
      SectionUi.View.(
        if geo.right_shown.(sec.index) then Right.view else Left.view)
      sec.albums busy_albums busy_tracks
      Library.refresh_albums_is_busy Library.refresh_tracks
      Library.reorder_albums views.albums views
      Album Query.album_attr_ex_string None Data.album_attrs `AlbumName
      (fun (album : Data.album) -> album.path) text_of color_of
      (fun lib -> sec.tracks.entries) (fun lib _ -> sec.tracks.entries)
      true false (fun album -> Some (Popup.Album album)) Run_view.albums_view;

    (* Divider *)
    if geo.right_shown.(sec.index) then
    (
      let left_width', _ =
        SectionUi.View.Divider.right geo.left_widths.(sec.index)
          (Geometry.left_min_w geo) (Geometry.left_max_w geo sec.index)
      in
      (* Possible drag of divider: update pane width *)
      if left_width' <> geo.left_widths.(sec.index) then
      (
        geo.left_widths.(sec.index) <- left_width';
        let abs_width, _ = Geometry.abstract_view_geo geo sec.index in
        let views = dir.observer.(sec.index).views in
        views.divider_width <- abs_width;
        Library.touch_views views;
        Library.save_dir sec dir;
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
      let is_sep = Data.is_separator track in
      let c1, normal =
        match track.status with
        | `Det | `Predet ->
          if track.pos = -1 || is_sep || Library.has_track lib track then
            Ui.text_color geo.ui, true
          else
            Ui.warn_color geo.ui, false
        | `Undet -> Ui.semilit_color (Ui.text_color geo.ui), true
        | `Invalid -> Ui.warn_color geo.ui, false
        | `Absent -> Ui.error_color geo.ui, false
      in
      if is_sep || track.path <> playing_path then c1 else
      if normal then `White else Api.Color.mix c1 `White
    in

    let prim_attr =
      if Library.current_is_playlist sec
      || Library.current_is_viewlist sec then `Pos else `FilePath
    in

    run_view st sec
      SectionUi.View.(
        if geo.lower_shown.(sec.index) then Lower.view else Left.view)
      sec.tracks busy_tracks busy_tracks
      Library.refresh_tracks_is_busy ignore
      Library.reorder_tracks views.tracks views
      Track Query.track_attr_ex_string (Some prim_attr) Data.track_attrs `Name
      (fun (track : Data.track) -> track.path) text_of color_of
      Library.selected (fun sec i -> [|sec.tracks.entries.(i)|])
      false (Library.current_is_plain_playlist sec)
      (fun track -> Some (Popup.Track track)) Run_view.tracks_view;

    (* Playlist file drag & drop *)
    Run_view.external_drop_on_tracks st sec;

    (* Divider *)
    if geo.lower_shown.(sec.index) then
    (
      let upper_height', _ =
        SectionUi.View.Divider.lower geo.upper_heights.(sec.index)
          (Geometry.upper_min_h geo) (Geometry.upper_max_h geo sec.index)
      in
      (* Possible drag of divider: update pane height *)
      if upper_height' <> geo.upper_heights.(sec.index) then
      (
        geo.upper_heights.(sec.index) <- upper_height';
        let _, abs_height = Geometry.abstract_view_geo geo sec.index in
        let views = dir.observer.(sec.index).views in
        views.divider_height <- abs_height;
        Library.touch_views views;
        Library.save_dir sec dir;
      )
    );
  )


(* Log pane *)

let run_log (st : state) =
  let lib = st.library in
  let log = Option.get lib.log in

  let (module WindowUi) = Option.get st.layout in
  let module LogUi = WindowUi.Library.Log in

  let selected = log.table.selected in
  let pp_row i = log.table.entries.(i) in
  (match LogUi.table log.columns log.heading log.table pp_row with
  | `None | `Scroll | `Move _ | `Drag _ | `Drop | `Abort
  | `Reorder _ | `HeadMenu _ ->
    ()

  | `Select ->
    (* New selection: override *)
    if Table.num_selected log.table > 1 then
      Table.reset_selected log.table selected;

  | `Click (Some i, _)  when Api.Mouse.is_pressed `Left ->
    (* Click: tweak selection to singleton and handle click *)
    State.focus_library st log.table;
    Table.deselect_all log.table;
    Table.select log.table i i;
    log.on_click log i;

  | `Click _ ->
    (* New selection: override *)
    State.focus_library st log.table;
    Table.reset_selected log.table selected;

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
    (* Right-click: run menu handler; override possible selection change *)
    State.focus_library st log.table;
    if Table.num_selected log.table > 1 then
      Table.reset_selected log.table selected;  (* override *)
    log.on_menu log loc;
  );

  if LogUi.Button.pick log.completed && Table.length log.table > 0 then
  (
    if Table.num_selected log.table = 0 then
    (
      Table.select log.table 0 0;
      Table.adjust_vscroll log.table 0 1 4;  (* page doesn't matter for 0 *)
    );
    log.on_click log (Option.get (Table.first_selected log.table));
  );

  Run_view.external_drop_on_log st log


(* Info pane *)

let run_browse_info (st : state) (sec : section) =
  let geo = st.geometry in

  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
  let module MessageUi = SectionUi.Message in

  if MessageUi.shown then
  (
    MessageUi.box ();
    let now = Unix.gettimeofday () in
    if sec.error <> "" && now -. sec.error_time < 10.0 then
      MessageUi.text (Ui.error_color geo.ui) `Regular true sec.error
    else if sec.current <> None then
    (
      let tr = Table.length sec.tracks in
      let al = Table.length sec.albums in
      let ar = Table.length sec.artists in
      let trs = Table.num_selected sec.tracks in
      let als = Table.num_selected sec.albums in
      let ars = Table.num_selected sec.artists in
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
  )


let run_log_info (st : state) =
  let geo = st.geometry in
  let lib = st.library in
  let log = Option.get lib.log in

  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(geo.library_split - 1) in
  let module MessageUi = SectionUi.Message in

  MessageUi.box ();
  MessageUi.text (Ui.text_color geo.ui) `Regular true log.info


(* Buttons *)

let run_browse_buttons (st : state) (sec : section) =
  let lib = st.library in

  let (module WindowUi) = Option.get st.layout in
  let (module SectionUi) = WindowUi.Library.sections.(sec.index) in
  let module EditUi = SectionUi.Edit in

  if EditUi.shown then
  (
    let active_if avail = if avail st sec then Some false else None in
(*
    let active_if2 avail1 avail2 =
      if avail1 st || avail2 st then Some false else None in
*)

    if EditUi.insert (active_if insert_avail) then
    (
      (* Click on Insert (Add) button: add directory or playlist *)
      insert st sec
    );

(*
    if EditUi.remove (active_if2 remove_avail remove_list_avail) then
*)
    if (remove_avail st sec || remove_list_avail st sec)
    && EditUi.(del sec.browser.focus || del_alt sec.browser.focus) then
    (
      (* Click on Remove (Del) button: remove directory or playlist *)
      let dir = Option.get (sec.current) in
      if Data.is_dir dir then
        remove st sec
      else if Data.is_playlist dir || Data.is_viewlist dir then
        remove_list st sec
    );

    if EditUi.create (active_if create_playlist_avail) then
    (
      (* Click on Create (New) button: create new playlist *)
      create_playlist st sec
    );

    if EditUi.view (active_if create_viewlist_avail) then
    (
      (* Click on View button: create new viewlist *)
      create_viewlist st sec
    );

    if EditUi.rescan (active_if rescan_one_avail) then
    (
      (* Click on Rescan (Scan) button: rescan directory, view, or files *)
      Option.iter (fun (dir : dir) ->
        let views = dir.observer.(sec.index).views in
        if views.tracks.shown <> None && Table.has_selection sec.tracks then
          Library.rescan_tracks lib `Thorough (Library.selected sec)
        else if
          views.albums.shown <> None && Table.has_selection sec.artists ||
          views.artists.shown <> None && Table.has_selection sec.albums ||
          sec.search.text <> ""
        then
          Library.rescan_tracks lib `Thorough sec.tracks.entries
        else
          Library.rescan_dirs lib `Thorough [|dir|]
      ) sec.current
    );

    let view =
      if st.playlist.table.focus
      then Run_view.playlist_view st
      else Run_view.tracks_view st sec
    in
    if EditUi.tag (active_if (fun st _sec -> Run_view.tag_avail st view)) then
    (
      (* Click on Tag button: execute tagging program *)
      Run_view.tag_button st view;
    )
  )


let run_log_buttons (st : state) =
  let lib = st.library in
  let log = Option.get lib.log in

  let (module WindowUi) = Option.get st.layout in
  let module LogUi = WindowUi.Library.Log in

  let ok = log.ok in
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

  (* Update after possible window resize *)
  geo.browser_width <-
    clamp (Geometry.browser_min_w geo) (Geometry.browser_max_w geo) geo.browser_width;

  (* Background rescanning *)
  Library.refresh_after_rescan lib;

  (* Pane divider *)
  let split = geo.library_split in
  let browser_widths' = Array.make (2 * split - 1) geo.browser_width in
  iter_visible_sections st (fun (sec : section) ->
    let (module SectionUi) = WindowUi.Library.sections.(sec.index) in

    (* Possible drag of divider: update pane width *)
    let browser_width', _ =
      SectionUi.Browser.divider geo.browser_width
        (Geometry.browser_min_w geo) (Geometry.browser_max_w geo)
    in
    browser_widths'.(sec.index) <- browser_width';
  );

  (* Sections *)
  iter_visible_sections st (fun sec ->
    let (module SectionUi) = WindowUi.Library.sections.(sec.index) in

    (* Update after possible window or pane resize *)
    geo.left_widths.(sec.index) <-
      clamp (Geometry.left_min_w geo) (Geometry.left_max_w geo sec.index)
        geo.left_widths.(sec.index);
    geo.upper_heights.(sec.index) <-
      clamp (Geometry.upper_min_h geo) (Geometry.upper_max_h geo sec.index)
        geo.upper_heights.(sec.index);

    (* Section divider *)
    if sec.index <> geo.library_split - 1 then
    (
      let i, n = sec.index, geo.library_split in

      let (module DividerUi) = WindowUi.Library.dividers.(i) in

      let y = Geometry.section_y geo (i + 1) in
      let minh = Geometry.section_min_h geo in
      let miny = (i + 1) * minh in
      let maxy = Geometry.library_h geo - (n - i - 1) * minh in
      let y1', _ = DividerUi.left y miny maxy in
      let y2', _ = DividerUi.right y miny maxy in
      let (w', y3'), _ =
        DividerUi.mid (geo.browser_width, y)
          (Geometry.browser_min_w geo, miny) (Geometry.browser_max_w geo, maxy)
          (-1, -1) (-1, -1)
      in
      DividerUi.groove ();

      let y' =
        if y1' <> y then y1' else
        if y2' <> y then y2' else
        if y3' <> y then y3' else y
      in
      let h = geo.section_heights.(i) in
      let h' = h + y' - y in
      browser_widths'.(split + sec.index) <- w';
      geo.section_heights.(sec.index) <- max minh h';
      geo.section_heights.(sec.index + 1) <-
        geo.section_heights.(sec.index + 1) + h - h';
      Geometry.clamp_sections geo (Some (sec.index, compare h' minh));
    );

    (* Actual UI *)
    run_browser st sec;

    if geo.log_shown <> Some sec.index then
    (
      run_browse_info st sec;
      run_browse_buttons st sec;
      run_views st sec;

      (* Keys *)
      let focus = sec.tracks.entries <> [||] &&
        (sec.browser.focus || sec.artists.focus || sec.albums.focus) in

      if SectionUi.Edit.copy focus then
      (
        (* Press of Copy key: write selected tracks to clipboard *)
        let s = Track.to_m3u sec.tracks.entries in
        Api.Clipboard.write win s;
      );
    );
  );

  (* Log *)

  if lib.log <> None then
  (
    run_log st;
    run_log_info st;
    run_log_buttons st;
  );

  let width = geo.browser_width in
  Array.iter (fun w ->
    if w <> width then geo.browser_width <- w
  ) browser_widths';

  Geometry.clamp_geo geo
