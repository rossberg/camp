(* UI Geometry *)

type t =
{
  ui : Ui.t;
  mutable scaling : int;
  mutable margin : int;
  mutable text : int;
  mutable pad_x : int;
  mutable pad_y : int;
  mutable label : int;
  mutable button_label : int;
  mutable gutter : int;
  mutable scrollbar : int;
  mutable reflection : int;
  mutable control_width : int;
  mutable control_height : int;
  mutable control_ratio : float option;
  mutable extension_width : int;
  mutable extension_height : int;
  mutable extension_side : Api.side;
  mutable playlist_shown : bool;
  mutable playlist_headers : bool;
  mutable library_shown : bool;
  mutable library_split : int;
  mutable section_heights : int array;
  mutable settings_shown : bool;
  mutable window : float * float * float * float;
  mutable log_shown : int option;
  mutable repair_log_columns : int iarray;
  mutable filesel_shown : bool;
  mutable popup_shown : Api.point option;
  mutable browser_width : int;
  mutable directories_width : int;
  mutable left_widths : int array;
  mutable right_shown : bool array;
  mutable upper_heights : int array;
  mutable lower_shown : bool array;
  mutable grid : int;
  mutable zoom_size : int;
  mutable zoom_pos : Api.point option;
  mutable zoom_info : bool;
  mutable zoom_text : int;
}


(* Constructor *)

let control_min_w = 360
let control_min_h = 160
let library_max_split = Library.max_sections

let make ui =
  {
    ui;
    scaling = 1;
    margin = 10;
    text = 14;
    pad_x = 1;
    pad_y = 1;
    label = 9;
    button_label = 9;
    gutter = 7;
    scrollbar = 11;
    reflection = 200;
    control_width = control_min_w * 5 / 4;
    control_height = control_min_h * 5 / 4;
    control_ratio = None;
    extension_width = 600;
    extension_height = 200;
    extension_side = `Right;
    playlist_shown = false;
    playlist_headers = false;
    library_shown = false;
    library_split = 1;
    section_heights = Array.make library_max_split 360;
    settings_shown = false;
    window = 1.0, 1.0, 1.0, 1.0;
    log_shown = None;
    repair_log_columns = [|200; 30; 300; 300|];
    filesel_shown = false;
    popup_shown = None;
    browser_width = 160;
    directories_width = 150;
    left_widths = Array.make library_max_split 200;
    right_shown = Array.make library_max_split false;
    upper_heights = Array.make library_max_split 200;
    lower_shown = Array.make library_max_split false;
    grid = 100;
    zoom_size = 500;
    zoom_pos = None;
    zoom_info = true;
    zoom_text = 28;
  }


(* Constants and derived parameters *)

let min_text_size = 8
let max_text_size = 64
let min_pad_size = 0
let max_pad_size = 8
let min_grid_size = 32
let max_grid_size = 1024
let min_zoom_size = 100
let max_zoom_size = 9999

let sx g x = x * g.control_width / control_min_w
let sy g y = y * g.control_height / control_min_h
let smin g v = min (sx g v) (sy g v)
let smax g v = max (sx g v) (sy g v)

let margin g = smin g g.margin
let sep g = smin g 4
let zoom_margin g = margin g / 2
let divider_w g = margin g

let text_h g = min max_text_size (smin g g.text)
let zoom_text_h g = min max_text_size (smin g g.zoom_text)
let pad_w g = smin g g.pad_x
let pad_h g = smin g g.pad_y
let line_h g = text_h g + 2 * pad_h g
let label_h g = min max_text_size (smin g g.label)
let button_label_h g = min max_text_size (smin g g.button_label)
let gutter_w g = sx g g.gutter
let scrollbar_w g = smin g g.scrollbar
let scrollbar_l g = smin g 1
let indicator_w g = smin g 7

let bottom_h g = line_h g + margin g
let footer_y g = - line_h g - (bottom_h g - line_h g)/2

let edit_sep g = sx g 5
let edit_w g = sx g 27
let edit_h g = line_h g + smin g 7

let extension_shown_w g = g.library_shown || g.filesel_shown
let extension_shown_h g = g.playlist_shown || g.settings_shown
let extension_left g = g.extension_side = `Left

let playlist_shown g = g.playlist_shown && not g.settings_shown
let settings_shown g = g.settings_shown
let library_shown g = g.library_shown && not g.filesel_shown
let filesel_shown g = g.filesel_shown
let log_shown g = g.log_shown
let popup_shown g = g.popup_shown <> None

let control_w g = g.control_width
let control_h g = g.control_height
let control_x g = if extension_shown_w g && extension_left g then -control_w g else 0
let control_y _g = 0

let extension_x g = if extension_shown_w g && extension_left g then 0 else control_w g - margin g
let extension_y g = control_y g + control_h g
let extension_w g = g.extension_width
let extension_h g = g.extension_height

let win_w g = control_w g + if extension_shown_w g then extension_w g else 0
let win_h g = control_h g + if extension_shown_h g then extension_h g else 0

let playlist_x g = control_x g
let playlist_y g = extension_y g
let playlist_w g = control_w g
let playlist_h g = if g.playlist_shown then extension_h g else 0

let settings_x g = control_x g
let settings_y g = extension_y g
let settings_w g = control_w g
let settings_h g = if g.settings_shown then extension_h g else 0

let library_x g = extension_x g
let library_y g = control_y g
let library_w g = if g.library_shown then extension_w g else 0
let library_h g = control_h g + extension_h g

let section_x g _i = library_x g
let section_y g i = library_y g + Array.(fold_left (+) 0 (sub g.section_heights 0 i))
let section_w g _i = library_w g
let section_h g i = g.section_heights.(i)

let log_x g = section_x g (Option.value g.log_shown ~default: 0)
let log_y g = section_y g (Option.value g.log_shown ~default: 0)
let log_w g = section_w g (Option.value g.log_shown ~default: 0)
let log_h g = section_h g (Option.value g.log_shown ~default: 0)

let filesel_x g = extension_x g
let filesel_y g = control_y g
let filesel_w g = if g.filesel_shown then extension_w g else 0
let filesel_h g = control_h g + extension_h g


(* Resizing limits *)

let live_win_w g = fst (Api.Window.size (Ui.window g.ui))
let live_win_h g = snd (Api.Window.size (Ui.window g.ui))

let browser_min_w g = sx g 160
let left_min_w g = sx g 40
let views_min_w g = 2 * left_min_w g
let section_min_w g = browser_min_w g + views_min_w g

let playlist_min_h g = 2 * line_h g + bottom_h g
let settings_min_h g = sx g 40 + 2 * margin g

let upper_min_h g = divider_w g + 3 * line_h g + scrollbar_w g + 3
let views_min_h g = 2 * upper_min_h g + bottom_h g
let section_min_h g = views_min_h g

let directories_min_w g = browser_min_w g
let files_min_w g = left_min_w g
let filesel_min_w g = directories_min_w g + files_min_w g

let browser_max_w g = extension_w g - views_min_w g
let directories_max_w g = extension_w g - files_min_w g
let section_max_w g _i = extension_w g - browser_min_w g
let left_max_w g _i = extension_w g - g.browser_width - left_min_w g
let upper_max_h g i = section_h g i - bottom_h g - upper_min_h g

let section_max_h g _i = library_h g - (g.library_split - 1) * section_min_h g

let extension_min_w g = max (section_min_w g) (filesel_min_w g)
let extension_min_h g = max (max (playlist_min_h g) (settings_min_h g)) (library_max_split * section_min_h g - control_min_h)
let extension_max_w g = live_win_w g - control_min_w
let extension_max_h g = live_win_h g - control_min_h

let control_max_w g = live_win_w g - extension_min_w g
let control_max_h g = live_win_h g - extension_min_h g

let win_min_w g flex_ctl flex_ext =
  (if flex_ctl then control_min_w else control_w g) +
  (if not (extension_shown_w g) then 0 else
   if flex_ext then extension_min_w g else extension_w g)
let win_min_h g flex_ctl flex_ext =
  (if flex_ctl then control_min_h else control_h g) +
  (if not (extension_shown_h g) then 0 else
   if flex_ext then extension_min_h g else extension_h g)
let win_max_w g flex_ctl flex_ext =
  if flex_ctl || flex_ext then
    fst (Api.Window.max_size (Ui.window g.ui))
  else win_w g
let win_max_h g flex_ctl flex_ext =
  if flex_ctl || flex_ext then
    snd (Api.Window.max_size (Ui.window g.ui))
  else win_h g

let win_min_x g = fst (Api.Window.min_pos (Ui.window g.ui))
let win_min_y g = snd (Api.Window.min_pos (Ui.window g.ui))
let win_max_x g = win_min_x g + fst (Api.Window.max_size (Ui.window g.ui))
let win_max_y g = win_min_y g + snd (Api.Window.max_size (Ui.window g.ui))

let scale_max g =
  let win = Ui.window g.ui in
  let sw, sh = Api.(mul (Window.max_size win) (Window.scale win)) in
  (* Temporarily reset control size to get minimal results for extension_min *)
  let cw, ch = g.control_width, g.control_height in
  g.control_width <- control_min_w;
  g.control_height <- control_min_h;
  let minw = control_min_w + extension_min_w g in
  let minh = control_min_h + extension_min_h g in
  g.control_width <- cw;
  g.control_height <- ch;
  max 1 (min (sw / minw) (sh / minh))


(* Validation *)

let control_ratio_accurate geo =
  (* May round either way *)
  Option.for_all (fun ratio ->
    geo.control_width = int_of_float (float geo.control_height *. ratio) ||
    geo.control_height = int_of_float (float geo.control_width /. ratio)
  ) geo.control_ratio

let check msg b = if b then [] else [msg]

let ok geo =
  check "window width in range"
    (win_w geo >= win_min_w geo true true) @
  check "window height in range"
    (win_h geo >= win_min_h geo true true) @
  check "text size in range"
    (geo.text >= min_text_size && geo.text <= max_text_size) @
  check "label size in range"
    (geo.label >= min_text_size && geo.label <= max_text_size) @
  check "button label size in range"
    (geo.button_label >= min_text_size && geo.button_label <= max_text_size) @
  check "grid size in range"
    (geo.grid >= min_grid_size && geo.grid <= max_grid_size) @
  check "control width in range"
    (geo.control_width >= control_min_w) @
  check "control height in range"
    (geo.control_height >= control_min_h) @
(*
  check "control ratio accurate"
    (control_ratio_accurate geo) @
*)
  check "extension width minimum positive"
   (extension_min_w geo >= 0) @
  check "extension height minimum positive"
   (extension_min_h geo >= 0) @
  (if not (extension_shown_w geo) then [] else
    check "extension width in range"
      (geo.extension_width >= extension_min_w geo)
  ) @
  (if not (extension_shown_h geo) then [] else
    check "extension height in range"
      (geo.extension_height >= extension_min_h geo)
  ) @
  check "library section heights sum up"
    (library_h geo = section_y geo geo.library_split) @
  (if not geo.library_shown then [] else
    check "browser width minimum positive"
      (browser_min_w geo >= 0) @
    check "browser width maximum larger than minimum"
      (browser_max_w geo >= browser_min_w geo) @
    check "browser width in range"
      ( geo.browser_width >= browser_min_w geo &&
        geo.browser_width <= browser_max_w geo ) @
    List.concat_map (fun i ->
      check "left view width in range"
        ( geo.left_widths.(i) >= left_min_w geo &&
          geo.left_widths.(i) <= left_max_w geo i ) @
      check "upper view height in range"
        ( geo.upper_heights.(i) >= upper_min_h geo &&
          geo.upper_heights.(i) <= upper_max_h geo i ) @
      []
    ) (List.init geo.library_split Fun.id) @
    []
  ) @
  (if not geo.filesel_shown then [] else
    check "directories width in range"
      ( geo.directories_width >= directories_min_w geo &&
        geo.directories_width <= directories_max_w geo ) @
    []
  ) @
  []


(* Divider Modifications *)

let clamp min max v =
  (*assert (min <= max);*)
  if v > max then max else
  if v < min then min else
  v

let check_geo geo (ww, wh) =
  let cw, ch = geo.control_width, geo.control_height in
  let ew, eh = geo.extension_width, geo.extension_height in
  let ww' = if extension_shown_w geo then cw + ew else cw in
  let wh' = if extension_shown_h geo then ch + eh else ch in
  if (ww, wh) <> (ww', wh') then
  (
    Printf.eprintf
      "[geo.check failure] win=%d,%d<>%d,%d ctl=%d,%d ext=%d,%d shown=%b,%b\n%!"
      ww wh ww' wh' cw ch ew eh (extension_shown_w geo) (extension_shown_h geo);
    if !App.debug_strict then failwith "geometry invariant violation"
  )

let change_geo geo x y w h dx dy dw dh dcw dch focusw focush flexcw flexch =
(*
  let win = Ui.window geo.ui in
  let x, y = Api.Window.pos win in
  let w, h = Api.Window.size win in
*)
  let cw, ch = geo.control_width, geo.control_height in
  let ew, eh = geo.extension_width, geo.extension_height in
  let shownw, shownh = extension_shown_w geo, extension_shown_h geo in
  let dew, deh = dw - dcw, dh - dch in

  if !App.debug_layout then
  (
    Printf.eprintf
      "  [geo.change] focus=%s%s flex_ctl=%b,%b\n%!"
      (match focush with `Top -> "T" | `Bot -> "B" | `Hor -> "H" | `None -> "")
      (match focusw with `Lft -> "L" | `Rgt -> "R" | `Ver -> "V" | `None -> "")
      flexcw flexch;
    Printf.eprintf
      "    win=%d%+d,%d%+d,%d%+d,%d%+d ctl=%d%+d,%d%+d ext=%d%+d,%d%+d\n%!"
      x dx y dy w dw h dh cw dcw ch dch ew dew eh deh;
  );

  (* Correct ratio *)
  let cw', ch' =
    match geo.control_ratio with
    | None -> cw + dcw, ch + dch
    | Some ratio ->
      (*  TL  T  TV T  TR
       *   +-----+-----+
       *  L|     V     |R
       * LH+--H--M--H--+RH
       *  L|     V     |R
       *   +-----+-----+
       *  BL  B  BV B  BR
       *
       *            -XW-XH -XW+XH +XW-XH +XW+XH
       *  -            r!     h      w      r
       *  L R          h!     h      h!     h
       *  T B          w!     w!     w      w
       *  TL TR BL BR  r!     h!     w!     r*
       *  V            -      -      h!     h
       *  TV BV        -      -      r!     r
       *  H            -      w!     -      w
       *  LH RH        -      r!     -      r
       *  M            -      -      -      r
       *
       * (! will affect window size)
       *)
      let cw', ch' = cw + dcw, ch + dch in
      let adapt_w () = int_of_float (float ch' *. ratio), ch' in
      let adapt_h () = cw', int_of_float (float cw' /. ratio) in
      match focusw, focush with
      | (`Lft | `Rgt | `Ver), `None -> adapt_h ()
      | `None, (`Top | `Bot | `Hor) -> adapt_w ()
      | `None, `None | (`Lft | `Rgt), (`Top | `Bot) when shownw <> shownh ->
        if shownw then adapt_w () else adapt_h ()
      | (`Lft | `Rgt), (`Top | `Bot) when shownw && shownh && cw' * ch' < cw * ch ->
        let ratio' = float cw' /. float ch' in
        if ratio' > ratio then adapt_w () else adapt_h ()
      | _, _ ->
        let ratio' = float cw' /. float ch' in
        if ratio' < ratio then adapt_w () else adapt_h ()
  in

  if !App.debug_layout && (cw' <> cw + dcw || ch' <> ch + dch) then
  (
    Printf.eprintf
      "    ratio=%.4f ctl=%d,%d(%.4f)->%d,%d(%.4f)~%d,%d(%.4f)\n%!"
      (Option.get geo.control_ratio)
      cw ch (float cw /. float ch)
      (cw + dcw) (ch + dch) (float (cw + dcw) /. float (ch + dch))
      cw' ch' (float cw' /. float ch');
  );

  let dcw', dch' = cw' - cw, ch' - ch in
  let corrw, corrh = dcw' - dcw, dch' - dch in
  let dw' = dw + if shownw then 0 else corrw in
  let dh' = dh + if shownh then 0 else corrh in
  let w', h' = w + dw', h + dh' in

  assert (shownw || dw' = dcw');
  assert (shownh || dh' = dch');

  (* Clamp window size *)
  let edge = (focusw = `Lft || focusw = `Rgt) && (focush = `Top || focush = `Bot) in
  let flexl = edge && focusw <> `Rgt in
  let flext = edge && focush <> `Bot in
  let flexr = edge && focusw <> `Lft in
  let flexb = edge && focush <> `Top in

  let minw = win_min_w geo flexcw true in
  let minh = win_min_h geo flexch true in
  let maxw = win_max_w geo flexcw true in
  let maxh = win_max_h geo flexch true in
  let minw' = if flexl || flexr then minw else clamp minw maxw w' in
  let minh' = if flext || flexb then minh else clamp minh maxh h' in
  let maxw' = if flexl || flexr then maxw else clamp minw maxw w' in
  let maxh' = if flext || flexb then maxh else clamp minh maxh h' in
  assert (minw <= maxw);
  assert (minh <= maxh);
  assert (minw' <= maxw');
  assert (minh' <= maxh');

  let w'', h'' = clamp minw' maxw' w', clamp minh' maxh' h' in

  (* Adjust window position *)
  let to_top = focush = `Top || focush <> `Bot && y >= win_max_y geo - h in
  let to_left =
    focusw = `Lft ||
    focusw <> `Rgt && (geo.extension_side = `Left || x >= win_max_x geo - w)
  in
  let minx, miny = win_min_x geo, win_min_y geo in
  let maxx, maxy = win_max_x geo - w'', win_max_y geo - h'' in
(*
  let minx' = if flexl || flext || flexb then minx else max minx x' in
  let miny' = if flext || flext || flexb then miny else max miny y' in
  let maxx' = if flexl then maxx - minw else min (maxx - minw) (max minx x') in
  let maxy' = if flext then maxy - minh else min (maxy - minh) (max miny y') in
  assert (minx' <= maxx');
  assert (miny' <= maxy');
*)

  let x' = x + dx - if to_left then dw' - dw + w'' - w' else 0 in
  let y' = y + dy - if to_top then dh' - dh + h'' - h' else 0 in
  let x'' = if dw = 0 && dh <> 0 then clamp minx maxx x' else x' in
  let y'' = if dw <> 0 && dh = 0 then clamp miny maxy y' else y' in

  if !App.debug_layout then
  (
    Printf.eprintf "    x=%d->%d~%d~%d[%d,%d] toleft=%b\n%!" x (x + dx) x' x'' minx maxx to_left;
    Printf.eprintf "    y=%d->%d~%d~%d[%d,%d] totop=%b\n%!" y (y + dy) y' y'' miny maxy to_top;
  );

  let dx'', dy'' = x'' - x, y'' - y in
  let dw'', dh'' = w'' - w, h'' - h in
  let dcw'' = dcw' + if flexcw then dw'' - dw' else 0 in
  let dch'' = dch' + if flexch then dh'' - dh' else 0 in
  let dew'' = dw'' - dcw'' in
  let deh'' = dh'' - dch'' in

  assert (shownw || dw'' = dcw'');
  assert (shownh || dh'' = dch'');

  let cw'', ch'' = cw + dcw'', ch + dch'' in
  let ew'', eh'' = ew + dew'', eh + deh'' in

  (* Clamp dividers *)
  let mincw = control_min_w in
  let minch = control_min_h in
  let minew = extension_min_w geo in
  let mineh = extension_min_h geo in
  let maxcw = w'' - (if shownw then minew else 0) in
  let maxch = h'' - (if shownh then mineh else 0) in
  let maxew = (if shownw then w'' else maxw) - mincw in
  let maxeh = (if shownh then h'' else maxh) - minch in

  if !App.debug_layout then
  (
    Printf.eprintf "    cw=%d~%d~%d[%d,%d]\n%!" cw cw' cw'' mincw maxcw;
    Printf.eprintf "    ew=%d~%d[%d,%d]\n%!" ew ew'' minew maxew;
    Printf.eprintf "    ch=%d~%d~%d[%d,%d]\n%!" ch ch' ch'' minch maxch;
    Printf.eprintf "    eh=%d~%d[%d,%d]\n%!" eh eh'' mineh maxeh;
  );

  assert (mincw <= maxcw);
  assert (minch <= maxch);
  assert (minew <= maxew);
  assert (mineh <= maxeh);

  let cw''', ch''' = clamp mincw maxcw cw'', clamp minch maxch ch'' in
  let ew''', eh''' = clamp minew maxew ew'', clamp mineh maxeh eh'' in

  let dcw''', dch''' = cw''' - cw, ch''' - ch in
  let dew''', deh''' = ew''' - ew, eh''' - eh in

  if !App.debug_layout then
  (
    Printf.eprintf "  [geo.changed] focus=%s%s flex_ctl=%b,%b\n%!"
      (match focush with `Top -> "T" | `Bot -> "R" | `Hor -> "H" | `None -> "")
      (match focusw with `Lft -> "L" | `Rgt -> "R" | `Ver -> "V" | `None -> "")
      flexcw flexch;
    Printf.eprintf
      "    win = %d%+d~%+d, %d%+d~%+d, %d%+d~%+d[%d,%d], %d%+d~%+d[%d,%d]\n%!"
      x dx dx'' y dy dy'' w dw dw'' minw' maxw' h dh dh'' minh' maxh';
    Printf.eprintf
      "    ctl = %d%+d~%+d[%d,%d], %d%+d~%+d[%d,%d]\n%!"
      cw dcw dcw''' mincw maxcw ch dch dch''' minch maxch;
    Printf.eprintf
      "    ext = %d%+d~%+d[%d,%d], %d%+d~%+d[%d,%d]\n%!"
      ew dew dew''' minew maxew eh deh deh''' mineh maxeh;
  );

  geo.control_width <- geo.control_width + dcw''';
  geo.control_height <- geo.control_height + dch''';
  geo.extension_width <- geo.extension_width + dew''';
  geo.extension_height <- geo.extension_height + deh''';

  (dx'', dy'', dw'', dh'')


let clamp_sections geo i_d_opt =
  if extension_shown_w geo then
  (
    let n = geo.library_split in
    let shs = Array.copy geo.section_heights in

    (* Make sure all individual sizes are in range *)
    let minh = section_min_h geo in
    for j = 0 to n - 1 do
      geo.section_heights.(j) <- clamp minh (section_max_h geo j) shs.(j)
;if geo.section_heights.(j) <> shs.(j) then
Printf.eprintf "    clamp %d %d->%d[%d,%d] libh=%d n=%d min=%d\n%!"
j shs.(j) geo.section_heights.(j) minh (section_max_h geo j)
(library_h geo) (geo.library_split - 1) (section_min_w geo)
;
    done;
    
    (* Excess size *)
    let dh = ref (win_h geo - section_y geo n) in

    (* Start and direction of fix-up *)
    let i, d = Option.value i_d_opt ~default: (n, -1) in

if !dh <> 0 then Printf.eprintf "    excess %d win=%d secs=%d=%s\n%!" !dh (win_h geo) (section_y geo n)
(String.concat"+"Array.(to_list(map string_of_int (sub geo.section_heights 0 n))));
    for k = 1 to n do
      let j = (i + d*k + n) mod n in
      if !dh > 0 then
      (
        geo.section_heights.(j) <- geo.section_heights.(j) + !dh;
Printf.eprintf "    fixup %d %+d\n%!" j !dh;
        dh := 0;
      )
      else if !dh < 0 then
      (
        let hi' = max minh (geo.section_heights.(j) + !dh) in
        dh := !dh + geo.section_heights.(j) - hi';
Printf.eprintf "    fixup %d %+d\n%!" j (hi' - geo.section_heights.(j));
        geo.section_heights.(j) <- hi';
      );
      geo.left_widths.(j) <-
        clamp (left_min_w geo) (left_max_w geo j) geo.left_widths.(j);
      geo.upper_heights.(j) <-
        clamp (upper_min_h geo) (upper_max_h geo j) geo.upper_heights.(j);
    done;

    assert (!dh = 0);
    assert (win_h geo = section_y geo geo.library_split);

(*
    let n = geo.library_split in
    let shs = Array.copy geo.section_heights in
    let lws = Array.copy geo.left_widths in
    let uhs = Array.copy geo.upper_heights in

    (* Make sure all individual sizes are in range *)
    for j = 0 to n - 1 do
      geo.section_heights.(j) <-
        clamp (section_min_h geo) (section_max_h geo i) shs.(j);
      geo.left_widths.(j) <- clamp (left_min_w geo) (left_max_w geo i) lws.(j);
      geo.upper_heights.(j) <-
        clamp (upper_min_h geo) (upper_max_h geo i) uhs.(j);
    done;

    (* Excess size *)
    let dh = ref (win_h geo - section_y geo geo.library_split) in

    (* First try to adjust sizes from i on *)
    if !dh >= 0 then
    (
      let i = Option.value i_opt ~default: (n - 2) in
      geo.section_heights.(i + 1) <- geo.section_heights.(i + 1) + !dh;
    )
    else
    (
      let i = Option.value i_opt ~default: (n - 1) in
      let minh = section_min_h geo in
      let order = List.(init (max 0 (n - i - 1)) ((+) (i + 1)) @ (init i) Fun.id) in
      List.iter (fun j ->
        let hi' = max minh (geo.section_heights.(j) - !dh) in
        dh := !dh - geo.section_heights.(j) + hi';
        geo.section_heights.(j) <- hi';
        geo.left_widths.(j) <- clamp (left_min_w geo) (left_max_w geo i) lws.(j);
        geo.upper_heights.(j) <-
          clamp (upper_min_h geo) (upper_max_h geo i) uhs.(j);
      ) order;
      assert (!dh = 0);
    );
    assert (win_h geo = section_y geo geo.library_split);
*)
    if !App.debug_layout && shs <> geo.section_heights then
    (
      let split xs =
        String.concat ":" (Array.to_list (Array.map string_of_int xs)) in
      Printf.eprintf "  sh=%s->%s lw=%s uh=%s\n%!"
        (split shs) (split geo.section_heights)
        (split geo.left_widths) (split geo.upper_heights)
    )
  )

let clamp_geo geo =
  if extension_shown_h geo then
  (
    let ch, eh = geo.control_height, geo.extension_height in

    (* Changing control pane size may change minima gradually *)
    while extension_h geo < extension_min_h geo do
      geo.control_height <- geo.control_height - 1;
      geo.extension_height <- geo.extension_height + 1;
    done;

    if !App.debug_layout
    && (ch, eh) <> (geo.control_height, geo.extension_height) then
    (
      Printf.eprintf "[geo.clamp h] win=%d ctl=%d->%d ext=%d->%d\n%!"
        (ch + eh) ch geo.control_height eh geo.extension_height
    )
  );
  if extension_shown_w geo then
  (
    let cw, ew = geo.control_width, geo.extension_width in

    (* Changing control pane size may change minima gradually *)
    while extension_w geo < extension_min_w geo do
      geo.control_width <- geo.control_width - 1;
      geo.extension_width <- geo.extension_width + 1;
    done;

    if !App.debug_layout
    && (cw, ew) <> (geo.control_width, geo.extension_width) then
    (
      Printf.eprintf "[geo.clamp w] win=%d ctl=%d->%d ext=%d->%d\n%!"
        (cw + ew) cw geo.control_width ew geo.extension_width
    );

    let bw = geo.browser_width in
    let dw = geo.directories_width in
    geo.browser_width <- clamp (browser_min_w geo) (browser_max_w geo) bw;
    geo.directories_width <-
      clamp (directories_min_w geo) (directories_max_w geo) dw;

    if !App.debug_layout && (
      bw <> geo.browser_width ||
      dw <> geo.directories_width
    )
    then
    (
      Printf.eprintf "  ext=%d,%d bw=%d->%d dw=%d->%d\n%!"
        geo.extension_width geo.extension_height
        bw geo.browser_width
        dw geo.directories_width
    );

    clamp_sections geo None;
  )


let change_split geo n i_d_opt =
  if n <> geo.library_split then
  (
(*
    let wh = library_h geo in
    let ahs =
      Array.mapi (fun i h ->
        if i < geo.library_split then float h /. float wh else 1.0 /. float n
      ) (Array.sub geo.section_heights 0 n)
    in
    let ratio = Array.fold_left (+.) 0.0 ahs in
    let ahs' = Array.map (fun ah -> ah /. ratio) ahs in

    let wh' = ref wh in
    let min_h = section_min_h geo in
    for i = 0 to n - 2 do
      let h = max min_h (int_of_float (ahs'.(i) *. float wh)) in
      geo.section_heights.(i) <- h;
      wh' := !wh' - h;
    done;
    (*assert (!wh' >= min_h);*)
    geo.section_heights.(n - 1) <- !wh';
*)
    geo.library_split <- n;
(*
    for i = 0 to n - 1 do
      geo.left_widths.(i) <-
        clamp (left_min_w geo) (left_max_w geo i) geo.left_widths.(i);
      geo.upper_heights.(i) <-
        clamp (upper_min_h geo) (upper_max_h geo i) geo.upper_heights.(i);
    done;
*)

Printf.eprintf "  [change_split %d %d %d]\n%!" n
(Option.value (Option.map fst i_d_opt) ~default: (-10))
(Option.value (Option.map snd i_d_opt) ~default: 0);
    clamp_sections geo i_d_opt;
  )


(* Resolution-independent Window Geometry *)

let concrete_geo geo : float * float * float * float =
  let x, y = Api.Window.pos (Ui.window geo.ui) in
  float x, float y, float geo.extension_width, float geo.extension_height

let abstract_geo geo scr (wx, wy, ww, wh) : float * float * float * float =
  let sx, sy = Api.Screen.min_pos scr in
  let sw, sh = Api.Screen.max_size scr in
  let sw', sh' = Api.sub (sw, sh) (control_w geo, control_h geo) in
  let cx = let cx = control_x geo in if cx >= 0 then cx else ww + cx in
  let cy = let cy = control_y geo in if cy >= 0 then cy else wh + cy in
  assert (cx >= 0 && cy >= 0);  (* relative position of control pane *)
  let lw, ph = geo.extension_width, geo.extension_height in
  let tweak q = if not (Float.is_finite q) then 1.0 else q in
  let ax = tweak (float (wx + cx - sx) /. float sw') in
  let ay = tweak (float (wy + cy - sy) /. float sh') in
  let aw = clamp 0.0 1.0 (tweak (float lw /. float sw')) in
  let ah = clamp 0.0 1.0 (tweak (float ph /. float sh')) in
  (ax, ay, aw, ah)

let update_geo geo scr (wx, wy, ww, wh) =
  assert (ww = geo.control_width + geo.extension_width);
  assert (wh = geo.control_height + geo.extension_height);
  clamp_geo geo;
  geo.window <- abstract_geo geo scr (wx, wy, ww, wh)

let apply_geo geo scr (ax, ay, aw, ah) : int * int * int * int =
  let sx, sy = Api.Screen.min_pos scr in
  let sw, sh = Api.Screen.max_size scr in
  let sw', sh' = Api.sub (sw, sh) (control_w geo, control_h geo) in
  let ew = clamp (extension_min_w geo) sw' (int_of_float (aw *. float sw')) in
  let eh = clamp (extension_min_h geo) sh' (int_of_float (ah *. float sh')) in
  geo.extension_width <- ew;
  geo.extension_height <- eh;
  let w, h = Api.add (ew, eh) (control_w geo, control_h geo) in
  let cx = let cx = control_x geo in if cx >= 0 then cx else w + cx in
  let cy = let cy = control_y geo in if cy >= 0 then cy else h + cy in
  assert (cx >= 0 && cy >= 0);  (* relative position of control pane *)
  let margin = margin geo in
  let clamp_x = clamp (- w + margin) (sw + control_w geo - margin) in
  let clamp_y = clamp (- h + margin) (sh + control_h geo - margin) in
  let x = clamp_x (int_of_float (ax *. float sw') - cx) + sx in
  let y = clamp_y (int_of_float (ay *. float sh') - cy) + sy in

  if !App.debug_layout then
  (
    Printf.eprintf
      "[geo.apply] abs=%.2f,%.2f,%.2f,%.2f concr=%d,%d,%d+%d,%d+%d\n%!"
      ax ay aw ah x y (control_w geo) ew (control_h geo) eh;
    Printf.eprintf "  scr=%d,%d,%d,%d @ %d\n%!" sx sy sw sh (scr :> int);
    Printf.eprintf "  ctl=%d~%d,%d~%d,%d,%d\n%!"
      (control_x geo) cx (control_y geo) cy (control_w geo) (control_h geo);
    Printf.eprintf "  ext=%d[%d,%d]~%d,%d[%d,%d]~%d\n%!"
      (int_of_float (aw *. float sw')) (extension_min_w geo) sw' ew
      (int_of_float (ah *. float sh')) (extension_min_h geo) sh' eh;
    Printf.eprintf "  win=%d[%d,%d]~%d%+d,%d[%d,%d]~%d%+d,%d,%d\n%!"
      (int_of_float (ax *. float sw') - cx) (- w + margin) (sw + control_w geo - margin) x sx
      (int_of_float (ah *. float sh') - cy) (- h + margin) (sh + control_h geo - margin) y sy
      w h
  );

  clamp_geo geo;

  x, y, win_w geo, win_h geo


let abstract_view_geo geo i : int * int =
  let w, h = geo.left_widths.(i), geo.upper_heights.(i) in
  let w', h' = left_max_w geo i - w, upper_max_h geo i - h in
  let aw = if w - left_min_w geo < w' then w else min (-1) (-w') in
  let ah = if h - upper_min_h geo < h' then h else min (-1) (-h') in
  aw, ah

let apply_view_geo geo i (aw, ah) =
  let w = if aw >= 0 then aw else left_max_w geo i + aw in
  let h = if ah >= 0 then ah else upper_max_h geo i + ah in
  geo.left_widths.(i) <- clamp (left_min_w geo) (left_max_w geo i) w;
  geo.upper_heights.(i) <- clamp (upper_min_h geo) (upper_max_h geo i) h


(* Persistence *)

let side_enum = ["left", `Left; "right", `Right]

let print_state geo =
  let open Text.Print in
  let scr = Api.Window.screen (Ui.window geo.ui) in
  let wx, wy = Api.Window.pos (Ui.window geo.ui) in
  let ww, wh = win_w geo, win_h geo in
  let ax, ay, aw, ah = abstract_geo geo scr (wx, wy, ww, wh) in
  record (fun geo -> [
    "win_pos", pair float float (ax, ay);
    "scaling", int geo.scaling;
    "buffered", bool (Ui.is_buffered geo.ui);
    "buffered_resize", bool (Ui.is_buffered_resize geo.ui);
    "native_win_resize", bool (Ui.is_native_window_resize geo.ui);
    "native_win_move", bool (Ui.is_native_window_move geo.ui);
    "color_palette", nat (Ui.get_palette geo.ui);
    "text_size", nat geo.text;
    "text_pad_x", nat geo.pad_x;
    "text_pad_y", nat geo.pad_y;
    "text_sdf", bool (Ui.font_is_sdf geo.ui);
    "ctl_width", nat geo.control_width;
    "ctl_height", nat geo.control_height;
    "play_open", bool geo.playlist_shown;
    "play_height", interval 0.0 1.0 ah;
    "play_headers", bool geo.playlist_headers;
    "lib_open", bool geo.library_shown;
    "lib_side", enum side_enum geo.extension_side;
    "lib_width", interval 0.0 1.0 aw;
    "browser_width", nat geo.browser_width;
    "lib_split", nat geo.library_split;
    "lib_height", (array nat) geo.section_heights;
    "upper_height", (array nat) geo.upper_heights;
    "left_width", (array nat) geo.left_widths;
    "directories_width", nat geo.directories_width;
    "grid", nat geo.grid;
    "repair_cols", iarray nat geo.repair_log_columns;
    "zoom_size", nat geo.zoom_size;
    "zoom_pos", option (pair nat nat) geo.zoom_pos;
    "zoom_text_size", nat geo.zoom_text;
  ]) geo

let print_intern geo =
  let open Text.Print in
  let x, y = Api.Window.pos (Ui.window geo.ui) in
  let w, h = Api.Window.size (Ui.window geo.ui) in
  print_state geo @@@
  record (fun geo -> [
    "win_pos", pair int int (x, y);
    "win_size", pair int int (w, h);
    "ext_width", nat geo.extension_width;
    "ext_height", nat geo.extension_height;
    "popup_shown", option (pair nat nat) geo.popup_shown;
  ]) geo

let parse_state geo =  (* assumes playlist and library loaded *)
  let open Text.Parse in
  let scr = Api.Window.screen (Ui.window geo.ui) in
  let sw, sh = Api.Screen.max_size scr in
  let smax = scale_max geo in
  let ax, ay, aw, ah = geo.window in
  let rax, ray, raw, rah = ref ax, ref ay, ref aw, ref ah in
  record (fun r ->
    apply (r $? "scaling")
      (num 1 smax ||| (pair (num 1 smax) (num 1 smax) >-> fst))
      (fun scale -> geo.scaling <- scale);
    apply (r $? "win_pos") (pair float float)
      (fun (x, y) -> rax := x; ray := y);
    apply (r $? "buffered") bool
      (fun b -> Ui.buffered geo.ui b);
    apply (r $? "buffered_resize") bool
      (fun b -> Ui.buffered_resize geo.ui b);
    apply (r $? "native_win_resize") bool
      (fun b -> Ui.native_window_resize geo.ui b);
    apply (r $? "native_win_move") bool
      (fun b -> Ui.native_window_move geo.ui b);
    apply (r $? "text_sdf") bool
      (fun b -> Ui.font_sdf geo.ui b);
    apply (r $? "color_palette") (num 0 (Ui.num_palette geo.ui - 1))
      (fun i -> Ui.set_palette geo.ui i);
    apply (r $? "text_size") (num min_text_size max_text_size)
      (fun h -> geo.text <- h);
    apply (r $? "text_pad_x") (num min_pad_size max_pad_size)
      (fun w -> geo.pad_x <- w);
    apply (r $? "text_pad_y") (num min_pad_size max_pad_size)
      (fun h -> geo.pad_y <- h);
    apply (r $? "ctl_width") (num control_min_w sw)
      (fun w -> geo.control_width <- w);
    apply (r $? "ctl_height") (num control_min_h sh)
      (fun h -> geo.control_height <- h);
    apply (r $? "play_open") bool
      (fun b -> geo.playlist_shown <- b);
    apply (r $? "play_height") (interval 0.0 1.0)
      (fun h -> rah := h);
    apply (r $? "play_headers") bool
      (fun b -> geo.playlist_headers <- b);
    apply (r $? "lib_open") bool
      (fun b -> geo.library_shown <- b);
    apply (r $? "lib_side") (enum side_enum)
      (fun s -> geo.extension_side <- s);
    apply (r $? "lib_width") (interval 0.0 1.0)
      (fun w -> raw := w);
    apply (r $? "browser_width") (num (browser_min_w geo) (browser_max_w geo))
      (fun w -> geo.browser_width <- w);
    apply (r $? "lib_height") (array (num (section_min_h geo) (win_h geo)))
      (fun hs -> geo.section_heights <- hs);
    apply (r $? "left_width") (
        (num (left_min_w geo) max_int >-> Array.make 1) |||
        (array (num (left_min_w geo) max_int))
      )
      (fun ws -> Array.blit ws 0 geo.left_widths 0 (min library_max_split (Array.length ws)));
    apply (r $? "upper_height") (
        (num (upper_min_h geo) max_int >-> Array.make 1) |||
        (array (num (upper_min_h geo) max_int))
      )
      (fun hs -> Array.blit hs 0 geo.upper_heights 0 (min library_max_split (Array.length hs)));
    apply (r $? "lib_split") (num 1 library_max_split)
      (fun n -> geo.library_split <- n);
    apply (r $? "directories_width") (num (directories_min_w geo) (directories_max_w geo))
      (fun w -> geo.directories_width <- w);
    apply (r $? "grid") (num min_grid_size max_grid_size)
      (fun w -> geo.grid <- w);
    apply (r $? "repair_cols") (iarray (num 10 1000))
      (fun ws -> if Iarray.length ws = 4 then geo.repair_log_columns <- ws);
    apply (r $? "zoom_size") (num min_zoom_size max_zoom_size)
      (fun w -> geo.zoom_size <- w);
    apply (r $? "zoom_pos") (option (pair nat nat))
      (fun po -> geo.zoom_pos <- po);
    apply (r $? "zoom_text_size") (num min_text_size max_text_size)
      (fun h -> geo.zoom_text <- h);

    geo.window <- (!rax, !ray, !raw, !rah);
  )

let pre_init geo =
  let scr = Api.Window.screen (Ui.window geo.ui) in
  let sw, sh = Api.Screen.max_size scr in
  let ww, wh = control_w geo, control_h geo in
  let wx, wy = (sw - ww)/2, (sh - wh)/2 in  (* default to mid-screen *)
  geo.window <- abstract_geo geo scr (wx, wy, ww, wh)

let init geo =
  if geo.scaling <> 1 then Ui.rescale geo.ui (geo.scaling - 1);
  let scr = Api.Window.screen (Ui.window geo.ui) in
  let r = apply_geo geo scr geo.window in
  if !App.debug_layout then
  (
    let x, y, w, h = r in
    Printf.eprintf "[geo.init] win=%d,%d,%d,%d\n%!" x y w h;
  );
  clamp_sections geo None;
  Ui.reset geo.ui r
