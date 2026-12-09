(* File Selection UI *)

open Audio_file

type state = State.t


(* Initiate *)

let library_error_flash = ref (fun _ -> assert false)

let filesel (st : state) kind access path ext f =
  let run path =
    try f path with Sys_error msg ->
      let op = match access with `Read -> "reading" | `Write -> "writing" in
      let sec = Some st.library.sections.(st.geometry.library_split - 1) in
      Library.error st.library sec ("Error " ^ op ^ " file " ^ path ^ ", " ^ msg);
      !library_error_flash st
  in
  if path <> "" then Filesel.set_dir_path st.filesel path;
  st.filesel.op <- Some Filesel.{kind; access; run};
  Filesel.init st.filesel;
  Edit.set st.filesel.input ext;
  Edit.move_begin st.filesel.input;
  State.focus_edit st st.filesel.input;
  st.geometry.filesel_shown <- true;
  (* Switch side if window exceeds respective border *)
  let geo = st.geometry in
  let win = Ui.window geo.ui in
  let wx, _ = Api.Window.pos win in
  let sx, _ = Api.Window.min_pos win in
  let sw, _ = Api.Window.max_size win in
  if geo.extension_side = `Left && wx <= sx then
    geo.extension_side <- `Right;
  if geo.extension_side = `Right && wx + Geometry.control_w geo >= sx + sw then
    geo.extension_side <- `Left


(* Runner *)

let run (st : state) =
  let fs = st.filesel in
  let geo = st.geometry in
  let op = Option.get fs.op in

  let (module WindowUi) = Option.get st.layout in
  let module FileselUi = WindowUi.Filesel () in

  (* Update after possible window resize *)
  geo.directories_width <-
    Geometry.clamp (Geometry.directories_min_w geo) (Geometry.directories_max_w geo)
    geo.directories_width;

  (* Directories *)

  (* Refresh drive list every 5 seconds *)
  if int_of_float (Unix.gettimeofday () *. 50.0) mod 50 = 0 then
    Filesel.refresh_roots fs;
  let dirs = fs.dirs in

  let pp_entry i =
    let dir = dirs.entries.(i) in
    let name =
      if File.dir dir.path <> dir.path then
        File.name dir.path
      else if dir.path = File.sep then
        dir.path
      else  (* Special case for Windows drives: strip slash *)
        String.(sub dir.path 0 (length dir.path - length File.sep))
    and c =
      if dir.path = Storage.home_dir
      || dir.folded
      && String.starts_with ~prefix: (File.(//) dir.path "") Storage.home_dir
      then `White
      else Ui.text_color geo.ui
    in
    let c' = if dir.accessible then c else Ui.semilit_color c in
    dir.nest, Some dir.folded, c', name
  in

  let dir = Filesel.selected_dir fs in
  let dir_ok =
    match FileselUi.Dirs.table dirs pp_entry true with
    | `None | `Scroll | `Move _ | `Drag _ | `Drop | `Abort -> false

    | `Select ->
      (* Select dir: refresh file list *)
      State.focus_filesel st dirs;
      if Table.num_selected dirs = 0 then
        Filesel.select_dir fs dir  (* override *)
      else
      (
        let dir = dirs.entries.(Filesel.selected_dir fs) in
        Filesel.set_dir_path fs dir.path;
      );
      false

    | `Fold i ->
      (* Click on triangle: fold/unfold entry *)
      let dir = dirs.entries.(i) in
      Filesel.fold_dir fs dir (not dir.folded);
      State.focus_filesel st fs.dirs;
      false

    | `Click (Some i, _)
      when Api.Mouse.(is_pressed `Left && is_double_click `Left) ->
      (* Double-click on file: change dir or copy to input and accept *)
      true

    | `Click (Some i, _) | `Menu (Some i, _) ->
      (* Click on dir name: switch view; ignore context menu *)
      if Api.Mouse.is_pressed `Left then
        State.focus_filesel st dirs;
      if Table.num_selected dirs = 0 then
        Filesel.select_dir fs dir  (* override *)
      else
      (
        let dir = dirs.entries.(i) in
        Filesel.set_dir_path fs dir.path;
      );
      false

    | `Click (None, _) | `Menu (None, _) ->
      (* Click into empty space: focus; ignore context menu *)
      State.focus_filesel st dirs;
      if Table.num_selected dirs = 0 then
        Filesel.select_dir fs dir;  (* override *)
      false
  in


  (* Files *)

  let files = fs.files in
  let cols = Filesel.columns fs in

  let pp_row i =
    let file = files.entries.(i) in
    let c =
      if file.name = fs.input.text then `White else Ui.text_color geo.ui in
    (if file.accessible then c else Ui.semilit_color c),
    Iarray.map (fun s -> `Text s) (Filesel.row file)
  in

  let ok =
    match FileselUi.Files.table cols (Some Filesel.heading) files pp_row with
    | `None | `Scroll | `Move _ | `Drag _ | `Drop | `Abort -> false

    | `Click (Some i, _)
      when Api.Mouse.(is_pressed `Left && is_double_click `Left) ->
      (* Double-click on file: change dir or copy to input and accept *)
      let file = files.entries.(i) in
      if not file.is_dir then
        Edit.set fs.input file.name;
      true

    | `Select | `Click (Some _, _) ->
      (* Selection change: adjust edit name; ignore context menu *)
      State.focus_filesel st files;
      Option.iter (fun i ->
        let file = files.entries.(i) in
        if not file.is_dir || op.kind = `Dir then
          Edit.set fs.input file.name
      ) (Filesel.selected_file fs);
      false

    | `Sort i ->
      (* Click on column header: reorder view accordingly *)
      Filesel.reorder_files fs i;
      false

    | `Resize ws ->
      (* Column resizing: update column widths *)
      fs.columns <- ws;
      false

    | `Reorder _ ->
      (* Column reordering: ignore *)
      false

    | `Click (None, _) ->
      (* Click into empty space: focus *)
      State.focus_filesel st files;
      false

    | `Menu _ ->
      (* Right-click on content: ignore *)
      State.focus_filesel st files;
      false

    | `HeadMenu _ ->
      (* Right-click on header: ignore *)
      State.focus_filesel st files;
      false
  in

  (* Input *)
  FileselUi.Input.label ();
  if FileselUi.Input.button () then
  (
    (* Click on File label: clear search *)
    if fs.input.text <> "" then
      Edit.clear fs.input;
  );

  let c = 
    Ui.(if File.is_name fs.input.text then text_color else error_color)
      geo.ui
  in
  let ch = FileselUi.Input.edit c fs.input in
  if fs.input.focus then
  (
    (* Have or gained focus: make sure it's consistent *)
    (*Filesel.deselect_file fs;*)
    State.defocus_all st;
    Filesel.focus_input fs;
  );
  let ok = ok || ch = Uchar.of_char '\n' in

  (* Buttons *)

  let is_write = (op.access = `Write) in
  let is_valid = fs.input.text <> "" && fs.input.text.[0] <> '.' in
  let dir_avail =
    fs.dirs.focus || fs.files.focus && Filesel.current_sel_is_dir fs in
  let file_avail =
    op.kind = `File && not dir_avail && Filesel.current_file_exists fs in
(*
  let dir_file_avail = dir_avail && op.kind = `Dir in
*)
  let dir_dir_avail =
    op.kind = `Dir && fs.dirs.focus in
  let dir_file_avail =
    op.kind = `Dir && not fs.dirs.focus && Filesel.current_dir_exists fs in
  let overwrite_avail = file_avail && is_write in
  let ok_avail = dir_dir_avail || dir_file_avail ||
    not (dir_avail || overwrite_avail) && (file_avail || is_write && is_valid)
  in

  let overwrite_button =
    overwrite_avail && not (FileselUi.Button.overwrite (Some true))
  and ok_button =
    not overwrite_avail &&
    if ok_avail then not (FileselUi.Button.ok (Some true))
    else FileselUi.Button.ok None
  and cancel_button =
    FileselUi.Button.cancel (Some false)
  in

  if
    (* Return on directories view entry *)
    (* (check first, since this overrides Return behaviour of OK button) *)
    dir_avail && fs.dirs.focus &&
    FileselUi.Key.(return1 () || return2 ())
  then
  (
    (* Fold/unfold directory entry *)
    let dir' = fs.dirs.entries.(Filesel.selected_dir fs) in
    Filesel.fold_dir fs dir' (not dir'.folded);
  )
  else if
    (* Overwrite or OK button, respective key, or double-click *)
    overwrite_avail && (overwrite_button || FileselUi.Key.overwrite2 ()) ||
    ok_avail && (ok_button || FileselUi.Key.ok2 () || ok) ||
    dir_dir_avail && FileselUi.Key.(overwrite1 () || overwrite2 () || dir_ok)
  then
  (
    (* Choose file or directory *)
    let path =
      if fs.dirs.focus then
        Filesel.current_dir_path fs
      else
        Option.get (Filesel.current_file_path fs)
    in
    op.run path;
    Filesel.reset fs;
    geo.filesel_shown <- false;
  )
  else if
    (* Return or double-click on files view directory entry *)
    dir_avail && (fs.files.focus || fs.input.focus) && op.kind <> `Dir &&
    FileselUi.Key.(return1 () || return2 () || ok)
  then
  (
    (* Open directory *)
    let dir' = fs.dirs.entries.(Filesel.selected_dir fs) in
    let file = fs.files.entries.(Option.get (Filesel.selected_file fs)) in
    Filesel.set_dir_path fs File.(dir'.path // file.name)
  );

  if cancel_button && geo.filesel_shown then
  (
    Filesel.reset fs;
    geo.filesel_shown <- false;
    State.focus_playlist st;
  );

  (* Pane divider *)

  let directories_width', _ = FileselUi.divider geo.directories_width
    (Geometry.directories_min_w geo) (Geometry.directories_max_w geo) in
  (* Possible drag of divider: update pane width *)
  geo.directories_width <- directories_width'
