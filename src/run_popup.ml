(* Run Popup UI *)

open Audio_file

type state = State.t


(* Zoom creation *)

let zoom (st : state) zoom =
  let geo = st.geometry in
  Popup.set_zoom st.popup zoom;
  geo.popup_shown <-
    if zoom = Current && geo.zoom_pos <> None then geo.zoom_pos else
    Some (Api.Mouse.pos (Ui.window geo.ui));
  if zoom <> Current then
    Ui.modal geo.ui "popup.zoom"
  else
    Ui.modal_rect geo.ui "run.zoom" (Some (0, 0, 0, 0))  (* one-frame dummy *)

let fullscreen (st : state) =
  let geo = st.geometry in
  let win = Ui.window geo.ui in
  Popup.fullscreen st.popup true;
  Api.Window.fullscreen win;
  Ui.modal_rect geo.ui "run.full" (Some (0, 0, max_int, max_int))


(* Custom Column edit creation *)

let save_custom (st : state) sec_opt =
  Option.iter (fun sec -> Option.iter (Library.save_dir sec) sec.current) sec_opt

let edit_custom (st : state) sec_opt (tab : _ Table.t)
  (view : _ Library.view) mouse kind attrs pos name s =
  let old_columns, old_sorting = view.columns, view.sorting in
  view.columns <- Iarray.of_list attrs;
  if Ui.has_modal_rect st.geometry.ui then
    Ui.modal_rect st.geometry.ui "popup.custom" None;
  let idx_opt = Option.map (fun (sec : Library.section) -> sec.index) sec_opt in
  Popup.set_custom st.popup idx_opt name s
    (fun s ->  (* valid *)
      match Query.parse_custom kind s with
      | Ok _ -> Library.error st.library sec_opt ""; true
      | Error s -> Library.error st.library sec_opt s; false
    )
    (fun name' s' ->  (* ok *)
      let attr, w = List.nth attrs pos in
      let attr' = `Custom (name', s', ref Data.Unset) in
      let attrs' =
        List.take pos attrs @ [attr', w] @ List.drop (pos + 1) attrs in
      view.columns <- Iarray.of_list attrs';
      view.sorting <-
        List.map (fun (a, o) -> (if a = attr then attr' else a), o) view.sorting;
      Table.dirty tab;
      save_custom st sec_opt;
    )
    (fun () ->  (* cancel *)
      view.columns <- old_columns;
      view.sorting <- old_sorting;
      Table.dirty tab;
      save_custom st sec_opt;
    );
  st.geometry.popup_shown <- Some mouse;
  Ui.modal st.geometry.ui "popup.custom"


(* Menu creation *)

let menu' (st : state) items op =
  let f =
    if Ui.has_modal_rect st.geometry.ui then
      (Ui.modal_rect st.geometry.ui "popup.menu" None; State.delay st)
    else ((|>) ())
  in f (fun () ->
    Popup.set_menu st.popup items op;
    st.geometry.popup_shown <- Some (Api.Mouse.pos (Ui.window st.geometry.ui));
    Ui.modal st.geometry.ui "popup.menu";
  )


let command_menu st cmds =
  menu' st (Iarray.map fst cmds) (fun k -> snd (Iarray.get cmds k) ())


(* Header Menu creation *)

let header_menu (st : state) sec_opt (tab : _ Table.t) (view : _ Library.view)
  kind pos current_attrs unused_attrs hide =
  let mouse = Api.Mouse.pos (Ui.window st.geometry.ui) in
  let c = Ui.text_color st.geometry.ui in
  let current_attrs' =
    if current_attrs <> [] then current_attrs else
    if pos >= Iarray.length view.columns then [] else
    [fst (Iarray.get view.columns pos)]
  and custom =
    if pos >= Iarray.length view.columns then None else
    match Iarray.get view.columns pos with
    | `Custom (l, s, _), _ -> Some (l, s)
    | _ -> None
  in
  let escape_name a =
    match Library.attr_name a with "" -> "\"\"" | name -> name in
  let removes =
    current_attrs' |>
    List.map (fun a ->
      `Entry (c, "Remove " ^ escape_name a, Layout.KeyBind.na,
        current_attrs <> []), a)
    |> List.sort compare
  and edits =
    current_attrs' |>
    List.map (fun a ->
      `Entry (c, "Edit " ^ escape_name a ^ "...", Layout.KeyBind.na,
        custom <> None))
    |> List.sort compare
  and adds =
    unused_attrs |>
    List.map (fun a ->
      `Entry (c, "Add " ^ Library.attr_name a, Layout.KeyBind.na, true), a)
    |> List.sort compare
  and customs =
    [ `Entry (c, "Add Custom Column...", Layout.KeyBind.na, true) ]
  in
  let sep = if removes = [] then [] else [`Separator] in
  let (items1 : _ iarray), f =
    Iarray.of_list
      List.(map fst removes @ edits @ sep @ map fst adds @ customs),
    (fun k ->
      let n = List.length removes in
      let n' = if removes = [] then 0 (* no sep *) else 2*n + 1 in
      let attrs = Iarray.to_list view.columns in
      if k < n then
      (
        (* Remove entry *)
        let _, attr = List.nth removes k in
        view.sorting <- List.filter (fun (a, _) -> a <> attr) view.sorting;
        let attrs' = List.filter (fun (a, _) -> a <> attr) attrs in
        view.columns <- Iarray.of_list attrs';
        save_custom st sec_opt;
      )
      else if k < 2*n then
      (
        (* Edit entry *)
        Option.iter (fun (l, s) ->
          edit_custom st sec_opt tab view mouse kind attrs pos l s
        ) custom;
      )
      else if k >= n' && k - n' < List.length adds then
      (
        (* Add entry *)
        let _, attr = List.nth adds (k - n') in
        let i = min (pos + 1) (List.length attrs) in
        let attrs' = List.take i attrs @ [attr, 40] @ List.drop i attrs in
        view.columns <- Iarray.of_list attrs';
        save_custom st sec_opt;
      )
      else
      (
        (* Add custom entry *)
        let attr' = `Custom ("", "", ref Data.Unset) in
        let i = min (pos + 1) (List.length attrs) in
        let attrs' = List.take i attrs @ [attr', 40] @ List.drop i attrs in
        edit_custom st sec_opt tab view mouse kind attrs' i "" "";
      )
    )
  in
  let items2 : _ iarray =
    if hide = None then [||] else
    [|
      `Separator;
      `Entry (c, "Hide Column Headers", Layout.KeyBind.na, true)
    |];
  in
  menu' st (Iarray.append items1 items2) (fun k ->
    if k < Iarray.length items1 then
      f k
    else
      Option.iter ((|>) ()) hide
  )


(* Runners *)

let run_menu (st : state) (menu : Popup.menu) =
  let geo = st.geometry in
  let pop = st.popup in
  let x, y = Option.get geo.popup_shown in

  let (module WindowUi) = Option.get st.layout in
  let module MenuUi = WindowUi.Menu () in

  match MenuUi.menu x y menu.hscroll menu.vscroll menu.items with
  | `None -> ()

  | `Close ->
    geo.popup_shown <- None;
    Popup.clear pop

  | `Click k ->
    let op = menu.op in
    geo.popup_shown <- None;
    Popup.clear pop;
    op k

  | `Scroll (h, v) ->
    menu.hscroll <- h;
    menu.vscroll <- v


let run_zoom (st : state) (zoom : Popup.zoom) =
  let geo = st.geometry in
  let ctl = st.control in

  let resizing = ref false in
  let closing = ref false in
  let zoom' =
    match zoom with
    | Track _ | Album _ as zoom -> zoom
    | Current ->
      match ctl.current with
      | Some track -> Popup.Track track
      | None -> Current
  in
  let path, aartist, atitle, year, artist, title, num =
    match zoom' with
    | Popup.Track track ->
      let artist = Data.track_attr_string track `Artist in
      let title = Data.track_attr_string track `Title in
      let aartist = Data.track_attr_string track `AlbumArtist in
      let atitle = Data.track_attr_string track `AlbumTitle in
      let num = String.trim (Data.track_attr_string track `DiscTrack) in
      track.path, aartist, atitle, Data.track_attr_string track `Year,
      artist, title,
      (if aartist = artist && atitle = title then "" else num)

    | Popup.Album (album : Data.album) ->
      album.path,
      Data.album_attr_string album `AlbumArtist,
      Data.album_attr_string album `AlbumTitle,
      Data.album_attr_string album `Year,
      "", "", ""

    | Popup.Current ->
      "", "", "", "", "", "", ""
  in
  let img_opt = Library.load_cover st.library (Ui.window geo.ui) path in
  let var = (zoom = Current) in
  let vis = if zoom = Current then ctl.zoom else `Cover in

  if st.popup.fullscreen then
  (
    let (module WindowUi) = Option.get st.layout in
    let module Fullscreen = WindowUi.Fullscreen() in

    let t =
      let ctl = st.control in
      match ctl.timemode with
      | `Elapse -> Control.(elapsed ctl)
      | `Remain -> -.Control.(length ctl -. elapsed ctl) (* generate -0.0 *)
    in
    let text_h, text_h' = Fullscreen.(text, text') in
    let time_w, time_h =
      if not geo.zoom_info then 0, 0 else
      Ui.time_width geo.ui text_h' true t, text_h'
    in

    let wx, wy, ww, wh = Ui.dim geo.ui Fullscreen.area in
    let w, h, annot =
      match vis with
      | `Cover ->
        let img = Option.value img_opt ~default: (Ui.nocover geo.ui) in
        let w, h = Ui.image_size geo.ui (ww, wh) `Shrink img in
        if w + time_w + 2*text_h <= ww
        || w + 2*text_h <= ww && h + time_h <= wh then
          w, h, `Right
        else
          let w, h =
            Ui.image_size geo.ui (ww, wh - time_w - 2*text_h) `Shrink img in
          w, h, `Right
      | `Turntable -> let d = min ww wh - 2*text_h in d, d, `Right
      | `Waveform | `Oscilloscope -> ww, wh, `Top
      | `Spectrum -> ww, min (wh * 4 / 5) (wh - 2*text_h'), `Bot
    in

    let x = (ww - w (*- if annot = `Right then 4*text_h' else 0*))/2 in
    let y = (wh - h (*- if annot = `Bot then 4*text_h' else 0*))/2 in
    let vis_area = Fullscreen.p, (max 0 x), (max 0 y), w, h in

    Fullscreen.background ();
    Run_visualization.run st vis_area vis ctl.zoom_buffer img_opt;

    if st.popup.volume_change > Unix.gettimeofday () -. 4.0 then
    (
      ignore (Fullscreen.Volume.bar st.control.volume);
      Fullscreen.Mute.text st.control.mute;
    );

    if geo.zoom_info then
    (
      Fullscreen.time true t;

      let text1 =
        if artist <> "" && title <> "" then
          artist ^ " - " ^ title
        else if zoom' = Current then
          "(ejected)"
        else
          title
      and text2 =
        atitle ^
        (if year = "" then "" else " (" ^ year ^ ")") ^
        (if num = "" then "" else ", track " ^ num)
      in

      let win = Ui.window geo.ui in
      match vis with
      | `Cover ->
        let th = text_h in
        let font = Ui.font geo.ui th in
        let c = `White in
        let w1 = Api.Draw.text_width win th font text1 in
        let w2 = Api.Draw.text_width win th font text2 in
        let xx = if w1 + w2 + 3 * geo.margin > h then - w - th else 0 in
        let x1, y1 = float (wx + x + w), float (wy + y + h) in
        let x2, y2 = float (wx + x + w + xx), float (wy + y + w2) in
        Api.Draw.rotate_text win x1 y1 th 270.0 c font text1;
        Api.Draw.rotate_text win x2 y2 th 270.0 c font text2;

      | `Turntable ->
        let th = text_h in
        let font = Ui.font geo.ui th in
        let c = `White in
        let xspace = 2 in
(*
        let _w1 = Api.Draw.text_width win th font text1 + xspace * Unicode.utf8_length text1 in
        let _w2 = Api.Draw.text_width win th font text2 + xspace * Unicode.utf8_length text1 in
*)
        let f, sin, cos = float, Float.sin, Float.cos in
        let circum = Float.pi *. f w in
        let r = f w /. 2.0 in
        let ox, oy = f (wx + x) +. r, f (wy + y) +. r in
        let rec circ_text r' d sgn s i =
          if i < String.length s then
          (
            let n = Unicode.utf8_code_length_from s i in
            let ss = String.sub s i n in
            let cw = Api.Draw.text_width win th font ss in
            let rot = 270.0 +. sgn *. 90.0 -. 360.0 *. d /. circum in
            let a = d /. circum *. 2.0 *. Float.pi in
            let x = ox +. r' *. sin a in
            let y = oy +. r' *. cos a in
            Api.Draw.rotate_text win x y th rot c font ss;
            circ_text r' (d +. sgn *. (f cw +. f (1 + xspace))) sgn s (i + n)
          )
        in
        circ_text (r +. 1.0) (circum /. 20.0) (+1.0) text1 0;
        circ_text (r +. 2.0 +. f th) (circum *. 0.75) (-1.0) text2 0;

      | _ ->
        Fullscreen.line1 `Right text1;
        Fullscreen.line2 `Right text2;
    );

    if zoom = Current then
    (
      let p = Fullscreen.p in
      let m = geo.margin in
      let timemode () =
        Ui.mouse geo.ui "full:time" (p, -time_w - m, 0, -1, time_h + m) `Left in
      let infomode () =
        Ui.mouse geo.ui "full:info" (p, ww/2, -2*text_h - m, -1, -1) `Left in

      let exit_full = ref false in
      Ui.except_modal geo.ui "full.click" (fun () ->
        if infomode () then
          geo.zoom_info <- not geo.zoom_info
        else if geo.zoom_info && timemode () then
          Control.toggle_timemode ctl
        else if Api.Mouse.is_released `Left then
          (* Make sure click isn't part of double click opening it *)
          closing := not (Api.Mouse.is_double_click `Left);
        if Fullscreen.close () then
          closing := true
        else if Fullscreen.exit () then
          exit_full := true
        else if Fullscreen.(info () || info2 ()) then
          geo.zoom_info <- not geo.zoom_info
        else if Fullscreen.cycle () then
        (
          if Api.Mouse.is_double_click `Right then
            exit_full := true
          else
            Control.cycle_zoom st.control;
        );
        let vol_delta = snd (Fullscreen.wheel ()) in
        if vol_delta <> 0.0 then  (* cf. Run_control.shift_volume *)
        (
          Control.volume st.control (ctl.volume +. 0.05 *. vol_delta);
          Popup.volume_change st.popup (Unix.gettimeofday ());
        )
      );
      if !exit_full then
      (
        Api.Window.restore (Ui.window geo.ui);
        Popup.fullscreen st.popup false;
      )
    )
  )
  else
  (
    let size w =
      match vis with
      | `Cover ->
        let img = Option.value img_opt ~default: (Ui.nocover geo.ui) in
        Ui.image_size geo.ui (w, w) `Shrink img
      | `Turntable | `Oscilloscope -> w, w
      | `Spectrum | `Waveform -> w, w/2
    in
    let inv_size (w, h) =
      match vis with
      | `Cover ->
        let img = Option.value img_opt ~default: (Ui.nocover geo.ui) in
        let w', h' = Ui.image_size geo.ui (w, w) `Shrink img in
        if w' = w then w else h
      | `Turntable | `Oscilloscope -> w
      | `Spectrum | `Waveform -> w
    in

    let (module WindowUi) = Option.get st.layout in
    let module Zoom =
      WindowUi.Zoom(struct let size = size let var = var end) in

    let text =
      (if aartist <> "" && atitle <> "" then
        aartist ^ " - " ^ atitle
      else
        atitle
      ) ^
      (if year = "" then "" else " (" ^ year ^ ")") ^
      (if num = "" then "" else ", track " ^ num)
    in
    Run_visualization.run st Zoom.image_area vis ctl.zoom_buffer img_opt;
    Zoom.text text;
    Zoom.refl ();

    (* Resize *)
    if zoom = Current then
    (
      let enter_full = ref false in
      Ui.except_modal geo.ui "zoom.click" (fun () ->
        (* Make sure click isn't part of double click opening it
         * and avoid interfering with popup movement. *)
        closing :=
          Api.Mouse.(is_released `Left && not (is_double_click `Left)) &&
          Zoom.drag () = `Click;
        if Zoom.cycle () then
        (
          if Api.Mouse.is_double_click `Right then
          (
            (* Undo previous cycling *)
            Control.uncycle_zoom st.control;
            enter_full := true;
          )
          else
            Control.cycle_zoom st.control
        );
        if Zoom.close () then
          closing := true
        else if Zoom.full () then
          enter_full := true;
      );
      if !enter_full then fullscreen st;

      Option.iter (fun ((x', y', w', h'), (lft, top, rgt, bot)) ->
        resizing := true;

        let ww, wh = Api.Window.size (Ui.window geo.ui) in
        let w, h = size geo.zoom_size in

        (* Correct ratio *)
        let ratio = float w /. float h in
        let ratio' = float w' /. float h' in
        let w'', h'' =
          let adapt_w () = int_of_float (float h' *. ratio), h' in
          let adapt_h () = w', int_of_float (float w' /. ratio) in
          if (lft || rgt) && not (top || bot) then
            adapt_h ()
          else if (top || bot) && not (lft || rgt) then
            adapt_w ()
          else if ratio' >= ratio then
            adapt_h ()
          else
            adapt_w ()
        in

        (* Adjust position *)
        let to_top = top || not bot && y' >= wh - h'' in
        let to_lft = lft || not rgt && x' >= ww - w'' in
        let x'' = max 0 (x' - if to_lft then w'' - w' else 0) in
        let y'' = max 0 (y' - if to_top then h'' - h' else 0) in

        geo.zoom_pos <- Some (x'', y'');
        geo.zoom_size <- inv_size (w'', h'');
        geo.popup_shown <- geo.zoom_pos;
      ) Zoom.resize
    )
  );

  if !closing (* visualisation zoom or fullscreen *)
  || zoom <> Current && Api.Mouse.is_released `Left (* cover zoom *)
  || zoom' = Current (* ejected *) then
  (
    if zoom = Current then
      Ui.modal_rect geo.ui "run.zoom" None
    else
      Ui.nonmodal geo.ui "run.zoom";
    geo.popup_shown <- None;
    Popup.clear st.popup;

    let win = Ui.window geo.ui in
    if Api.Window.is_fullscreen win then Api.Window.restore win;
  )


let run_custom (st : state) (custom : Popup.custom) =
  let geo = st.geometry in

  let (module WindowUi) = Option.get st.layout in
  let module CustomUi = WindowUi.Custom () in

  Ui.nonmodal geo.ui "run.custom";

  let name = custom.name.text in
  let expr = custom.expr.text in
  let expr_color =
    Ui.(if custom.valid custom.expr.text then text_color else error_color) in

  let _ = CustomUi.name custom.name in
  if custom.name.focus then Edit.defocus custom.expr;

  let _ = CustomUi.text (expr_color geo.ui) custom.expr in
  if custom.expr.focus then Edit.defocus custom.name;

  let ok = CustomUi.Key.(ok () || ok2 ()) in
  let cancel = CustomUi.Key.cancel () in

  if custom.name.text <> name || custom.expr.text <> expr then
    custom.ok custom.name.text custom.expr.text;  (* update live *)

  if ok || cancel then
  (
    if cancel then custom.cancel ();
    geo.popup_shown <- None;
    Popup.clear st.popup;
    Option.iter (fun i ->
      Library.error st.library (Some st.library.sections.(i)) ""
    ) custom.section;
  )
  else
  (
    Ui.modal geo.ui "run.custom";
  )


let run (st : state) =
  match st.popup.kind with
  | None -> ()
  | Some (`Zoom zoom) -> run_zoom st zoom
  | Some (`Menu menu) -> run_menu st menu
  | Some (`Custom custom) -> run_custom st custom
