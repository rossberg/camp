(* Debugging Aid *)

(* Log Raylib calls *)
module Raylib =
struct
  include Raylib
  let _log fmt = Printf.ksprintf (Printf.eprintf "[Raylib.%s]\n%!") fmt
  let _log1 fmt = Printf.ksprintf (Printf.eprintf "[Raylib.%s] => %!") fmt
  let _log2 fmt = Printf.ksprintf (Printf.eprintf "%s\n%!") fmt

(* Log window functions
  let init_window w h s =
    _log "init_window %d %d \"%s\"" w h s;
    init_window w h s
  let set_window_size w h =
    _log "set_window_size %d %d" w h;
    set_window_size w h
  let set_window_position x y =
    _log "set_window_position %d %d" x y;
    set_window_position x y
  let set_config_flags flags =
    _log "set_config_flags 0x%x" (Raylib.ConfigFlags.to_int flags);
    set_config_flags flags
  let set_window_state flags =
    _log "set_window_state 0x%x" (Raylib.ConfigFlags.to_int flags);
    set_window_state flags
  let clear_window_state flags =
    _log "clear_window_state 0x%x" (Raylib.ConfigFlags.to_int flags);
    clear_window_state flags
  let maximize_window () =
    _log1 "maximize_window ()";
    maximize_window ();
    let point_of_vec2 v = Vector2.(int_of_float (x v), int_of_float (y v)) in
    let x, y = point_of_vec2 (get_window_position ()) in
    let w, h = get_screen_width (), get_screen_height () in
    _log2 "x=%d y=%d w=%d h=%d" x y w h
  let minimize_window () =
    _log "minimize_window ()";
    minimize_window ()
  let restore_window () =
    _log "restore_window ()";
    restore_window ()
  let close_window () =
    _log "close_window ()";
    close_window ()
*)

(* Log Image and Texture functions
  let pixelformat image =
    try Rlgl.get_pixel_format_name (Image.format image) with Failure _ -> "FAILURE"
  let load_image path =
    _log1 "load_image \"%s\"" path;
    let image = load_image path in
    _log2 "image(%dx%dx%s)"
      (Image.width image) (Image.height image) (pixelformat image);
    image
  let load_image_from_memory ext data len =
    _log1 "load_image_from_memory \"%s\" \"%s\" %d"
      ext
      String.(escaped (if length data < 12 then data else sub data 0 8 ^ "..."))
      len;
    let image = load_image_from_memory ext data len in
    _log2 "image(%dx%dx%s)"
      (Image.width image) (Image.height image) (pixelformat image);
    image
  let image_from_image image rect =
    _log1 "image_from_image image(%dx%dx%s) rect(%.0f,%.0f,%.0f,%.0f)"
      (Image.width image) (Image.height image) (pixelformat image)
      (Rectangle.x rect) (Rectangle.y rect)
      (Rectangle.width rect) (Rectangle.height rect);
    let image' = image_from_image image rect in
    _log2 "image(%dx%dx%s)"
      (Image.width image') (Image.height image') (pixelformat image');
    image
  let gen_image_font_atlas glyphs size padding pack =
    _log1 "gen_image_font_atlas glyphs %d %d %d" size padding pack;
    let image, recs = Raylib.gen_image_font_atlas glyphs size padding pack in
    _log2 "image(%dx%dx%s), recs"
      (Image.width image) (Image.height image) (pixelformat image);
    image, recs
  let unload_image image =
    _log "unload_image image(%dx%dx%s)"
      (Image.width image) (Image.height image) (pixelformat image);
    unload_image image

  module Texture =
  struct
    include Texture
    let create id w h mipmaps format =
      _log1 "Texture.create %d %d %d mipmaps %s"
        (Unsigned.UInt.to_int (TextureId.to_uint id)) w h
        (Rlgl.get_pixel_format_name format);
      let texture = Texture.create id w h mipmaps format in
      _log2 "texture(%d)"
        (Unsigned.UInt.to_int (TextureId.to_uint (Texture.id texture)));
      texture
  end
  let load_texture_from_image image =
    _log1 "load_texture_from_image image(%dx%dx%s)"
      (Image.width image) (Image.height image)
      (Rlgl.get_pixel_format_name (Image.format image));
    let texture = load_texture_from_image image in
    _log2 "texture(%d)"
      (Unsigned.UInt.to_int (TextureId.to_uint (Texture.id texture)));
    texture
  let unload_texture texture =
    _log "unload_texture texture(%d)"
      (Unsigned.UInt.to_int (TextureId.to_uint (Texture.id texture)));
    unload_texture texture
  let set_texture_filter texture filter =
    _log "set_texture_filter texture(%d) %d"
      (Unsigned.UInt.to_int (TextureId.to_uint (Texture.id texture)))
      (TextureFilter.to_int filter);
    set_texture_filter texture filter

  let load_render_texture w h =
    _log1 "load_render_texture %d %d" w h;
    let buffer = Raylib.load_render_texture w h in
    _log2 "rendertexture(%d,texture(%d))"
      (Unsigned.UInt.to_int (FramebufferId.to_uint (RenderTexture.id buffer)))
      (Unsigned.UInt.to_int
        (TextureId.to_uint (Texture.id (RenderTexture.texture buffer))));
    buffer
  let unload_render_texture buffer =
    _log "unload_render_texture rendertexture(%d,texture(%d))"
      (Unsigned.UInt.to_int (FramebufferId.to_uint (RenderTexture.id buffer)))
      (Unsigned.UInt.to_int
        (TextureId.to_uint (Texture.id (RenderTexture.texture buffer))));
    unload_render_texture buffer
*)

(* Log audio functions
  let init_audio_device () =
    _log "init_audio_device ()";
    init_audio_device ()
  let set_audio_stream_buffer_size_default n =
    _log "set_audio_stream_buffer_size_default %d" n;
    set_audio_stream_buffer_size_default n
  let set_master_volume x =
    _log "set_master_volume %.2f" x;
    set_master_volume x
  let load_music_stream path =
    _log1 "load_music_stream \"%s\"" path;
    let music = load_music_stream path in
    _log2 "music(%d)" (Music.ctx_type music);
    music
  (*
  let update_music_stream music =
    _log "update_music_stream music(%d)" (Music.ctx_type music);
    update_music_stream music
  *)
  let play_music_stream music =
    _log "play_music_stream music(%d)" (Music.ctx_type music);
    play_music_stream music
  let pause_music_stream music =
    _log "pause_music_stream music(%d)" (Music.ctx_type music);
    pause_music_stream music
  let resume_music_stream music =
    _log "resume_music_stream music(%d)" (Music.ctx_type music);
    resume_music_stream music
  let stop_music_stream music =
    _log "stop_music_stream music(%d)" (Music.ctx_type music);
    stop_music_stream music
  let seek_music_stream music time =
    _log1 "seek_music_stream music(%d) %.2f" (Music.ctx_type music) time;
    seek_music_stream music time;
    let played = get_music_time_played music in
    let length = get_music_time_length music in
    _log2 "%.2f/%.2fs" played length
  (*
  let is_music_stream_playing music =
    _log1 "is_music_stream_playing music(%d)" (Music.ctx_type music);
    let b = is_music_stream_playing music in
    _log2 "%b" b;
    b
  let get_music_time_played music =
    _log1 "get_music_time_played music(%d)" (Music.ctx_type music);
    let played = get_music_time_played music in
    let length = get_music_time_length music in
    _log2 "%.2f/%.2fs" played length;
    played
  let get_music_time_length music =
    _log1 "get_music_time_length music(%d)" (Music.ctx_type music);
    let length = get_music_time_length music in
    _log2 "%.2fs" length;
    length
  *)
  let unload_music_stream music =
    _log "unload_music_stream music(%d)" (Music.ctx_type music);
    unload_music_stream music
  (*
  let attach_audio_mixed_processor f =
    _log "attach_audio_mixed_processor func";
    attach_audio_mixed_processor f
  let detach_audio_mixed_processor f =
    _log "detach_audio_mixed_processor func";
    detach_audio_mixed_processor f
  *)
*)
end
(* *)


(* Raylib low-level helpers *)

let raylib_begin_drawing_light () =
  Raylib.begin_drawing ()

let raylib_end_drawing_light () =
  Raylib.Rlgl.draw_render_batch_active ();
  Raylib.swap_screen_buffer ()

let raylib_begin_mode_2d_scale sx sy =
  Raylib.Rlgl.draw_render_batch_active ();
  Raylib.Rlgl.push_matrix ();
  Raylib.Rlgl.(matrix_mode MatrixMode.modelview);
  Raylib.Rlgl.scalef (float sx) (float sy) 1.0

let raylib_end_mode_2d_scale () =
  Raylib.Rlgl.draw_render_batch_active ();
  Raylib.Rlgl.pop_matrix ()


(* Graphics/sound API abstraction *)

open Audio_file


(* Base types *)

type path = File.path
type time = float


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

let add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)
let sub (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)
let mul (x1, y1) (x2, y2) = (x1 * x2, y1 * y2)

let inside (x, y) (x', y', w, h) =
  x' <= x && x < x' + w && y' <= y && y < y' + h

let point_of_vec2 v =
  Raylib.Vector2.(int_of_float (x v), int_of_float (y v))

let vec2_of_point (x, y) =
  Raylib.Vector2.create (float x) (float y)

let floats_of_vec2 v =
  Raylib.Vector2.(x v, y v)


(* OS-specific Nonsense *)

let is_win =
  Sys.win32

let is_mac =
  Sys.unix &&
  let ic = Unix.open_process_in "uname" in
  let uname = input_line ic in
  close_in ic;
  uname = "Darwin"


(* Per-frame Actions *)

let before_frame_start = ref []
let after_frame_start = ref []
let before_frame_finish = ref []
let after_frame_finish = ref []


(* Screen *)

type screen = int

module Screen =
struct
  type monitor = {outer : rect; inner : rect}  (* unscaled *)

  let scale = ref (1, 1)

  let sx x = x * fst !scale
  let sy y = y * snd !scale
  let ux x = (x + fst !scale / 2) / fst !scale
  let uy y = (y + snd !scale / 2) / snd !scale
  let ufx x = x /. float (fst !scale)
  let ufy y = y /. float (snd !scale)
  let sxy (x, y) = (sx x, sy y)
  let uxy (x, y) = (ux x, uy y)
  let ufxy (x, y) = (ufx x, ufy y)
  let uxywh (x, y, w, h) = (ux x, uy y, ux w, uy h)

  let monitors = ref ([||] : monitor iarray)

  let init_monitors current_opt =
    (* Open dummy window to initialize GLFW for monitor queries to work. *)
    if current_opt = None then
      Raylib.(set_config_flags ConfigFlags.(
        window_undecorated + window_resizable + window_highdpi + window_hidden));
    if current_opt = None then Raylib.init_window 1 1 "";
    let current' = Raylib.get_current_monitor () in
    let current = Option.value current_opt ~default: current' in
    let monitor_count = Raylib.get_monitor_count () in
    monitors := Iarray.init monitor_count (fun i ->
      let sx, sy = point_of_vec2 (Raylib.get_monitor_position i) in
      let sw, sh = Raylib.(get_monitor_width i, get_monitor_height i) in
      let outer = sx, sy, sw, sh in
      let inner' = Glfw.get_monitor_workarea i in
      let _, _, iw, ih = inner' in
      let inner = if iw * ih = 0 then outer else inner' in

      if !App.debug_layout then
      (
        let x, y, w, h = inner in
        Printf.eprintf
          "[api.screen %d] pos=%d,%d,%d,%d limit=%d,%d,%d,%d"
          i sx sy sw sh x y w h;
        if i = current then
        (
          let wx, wy = Glfw.get_window_pos () in
          let ww, wh = Glfw.get_window_size () in
          Printf.eprintf " current\n  win=%d,%d,%d,%d" wx wy ww wh;
        );
        Printf.eprintf "\n%!";
      );

      {outer; inner}
    );
    if current_opt = None then Raylib.close_window ();
    current


  let init () =
    let current = init_monitors None in

    (* Default scaling factor. *)
    let min_h = Iarray.fold_left
      (fun h {outer = _, _, _, h'; _} -> min h h') 0 !monitors in
    scale :=
      if min_h > 2880 (* 8K *) then (4, 4) else
      if min_h > 1440 (* 4K *) then (2, 2) else (1, 1);

    current

  let update current =
    let {outer; inner} = Iarray.get !monitors current in
    let _, _, w', h' as inner' = Glfw.get_monitor_workarea current in
    if inner = inner' || w' * h' = 0 then None else
    (
      let current' = init_monitors (Some current) in

      if !App.debug_layout then
      (
        let {outer = outer'; inner = inner'} = Iarray.get !monitors current in
        let x, y, w, h = outer in
        let x', y', w', h' = outer' in
        Printf.eprintf
          "[api.screen change outer] %d,%d,%d,%d @ %d -> %d,%d,%d,%d @ %d\n%!"
          x y w h current x' y' w' h' current';
        if inner <> inner' then
        (
          let min_x, min_y, max_w, max_h = outer in
          let min_x', min_y', max_w', max_h' = outer' in
          Printf.eprintf "[api.screen change inner] %d,%d,%d,%d -> %d,%d,%d,%d\n%!"
            min_x min_y max_w max_h min_x' min_y' max_w' max_h'
        );
      );

      Some current'
    )

  let num () = Iarray.length !monitors

  let screen pos =
    Option.value ~default: 0
      (Iarray.find_index (fun mon -> inside (sxy pos) mon.outer) !monitors)

  let mon scr = Iarray.get !monitors scr
  let pos scr = let {outer = x, y, _, _; _} = mon scr in uxy (x, y)
  let size scr = let {outer = _, _, w, h; _} = mon scr in uxy (w, h)
  let rect scr = let {outer = r; _} = mon scr in uxywh r
  let min_pos scr = let {inner = x, y, _, _; _} = mon scr in uxy (x, y)
  let max_size scr = let {inner = _, _, w, h; _} = mon scr in uxy (w, h)
end


(* Window *)

type window = unit
type buffer = {texture : Raylib.RenderTexture.t; scale : size}
type icon = Raylib.Image.t

module Window =
struct
  open Screen

  let current_screen = ref (-1)
  let current_pos = ref (0, 0)   (* buffered during minimization *)
  let current_size = ref (0, 0)  (* target (virtual current) size for drawing *)
  let current_buffer = ref None  (* current buffer for refresh *)
  let fullscreened = ref false
  let in_frame = ref false       (* flag to assert proper frame bracketing *)
  let dragging = ref None        (* mouse origin for dragging in progress *)
  let resizing = ref false       (* waiting for callback from set_size/rect *)

  let update () =
    if not (!fullscreened || Raylib.is_window_minimized ()) then
    (
      if !dragging = None then current_pos := Glfw.get_window_pos ();
      current_size := Glfw.get_window_size ();
    )

  (* We have to set the window position before events are processed,
   * and the window size after. Otherwise we're seeing strange bobbing. *)
  let _ = before_frame_start :=
    (fun () ->
      assert (not !in_frame);
      in_frame := true;
      update ();
    ) :: !before_frame_start
  let _ = after_frame_finish :=
    (fun () ->
      assert !in_frame;
      in_frame := false;
      Raylib.(set_exit_key Key.Null);  (* seems to be reset somehow? *)
    ) :: !after_frame_finish

  let draw_buffer = ref (fun _ -> assert false)

  let init x y w h title =
    Raylib.(set_trace_log_level TraceLogLevel.Warning);
    Raylib.(set_exit_key Key.Null);
    Raylib.set_target_fps 60;

    current_screen := Screen.init ();

    Raylib.(set_config_flags
      ConfigFlags.(window_undecorated + window_always_run +
        (*Window_transparent +*) vsync_hint + msaa_4x_hint));
    Raylib.init_window (max 1 (sx w)) (max 1 (sy h)) title; (* avoid 0 on Mac *)
    Raylib.set_window_position (sx x) (sy y);
    Raylib.(clear_window_state ConfigFlags.window_hidden);

    let resize w h =
      Option.iter (fun buf ->
        if !resizing then
        (
          raylib_begin_drawing_light ();
          !draw_buffer () 0 0 w h buf;
          raylib_end_drawing_light ();
          resizing := false;
        )
      ) !current_buffer
    in
    Glfw.set_window_size_callback resize;

    update ()

  let closed () = Raylib.window_should_close ()

  let screen () = !current_screen
  let pos () =
    uxy (if !fullscreened then Screen.pos !current_screen else !current_pos)
  let size () =
    let size =
      (* Make sure to bypass any of Raylib's or our buffering *)
      if !fullscreened then
        Raylib.(
          get_monitor_width !current_screen,
          get_monitor_height !current_screen
        )
      else !current_size
    in uxy size
  let rect () = let x, y = pos () and w, h = size () in x, y, w, h

  let pre_move = ref (fun _ -> assert false)
  let post_move = ref (fun _ -> assert false)

  let set_pos () x y =
    assert (not !in_frame);
    let ctxt = !pre_move () in
    Raylib.set_window_position (sx x) (sy y);
    update ();
    !post_move ctxt

  let set_size () w h =
    assert (not !in_frame);
    assert (not !fullscreened);
    resizing := true;
    Raylib.set_window_size (sx w) (sy h);
    update ()

  let set_rect () x y w h =
    assert (not !in_frame);
    let ctxt = !pre_move () in
    resizing := true;
    Glfw.set_window_rect (sx x) (sy y) (sx w) (sy h);
    update ();
    !post_move ctxt

  let set_screen () scr = current_screen := scr
  let set_icon () img = if not is_mac then Raylib.set_window_icon img

  let mouse_abs_pos = ref (fun _ -> assert false)
  let update_screen () =
    let scr = !current_screen in
    let {inner; _} = Screen.mon scr in
    let scr' = Option.value (Screen.update scr) ~default: scr in
    let scr'' =
      if !dragging = None then scr' else Screen.screen (!mouse_abs_pos ()) in
    let {inner = inner'; _} = Screen.mon scr'' in
    if scr = scr' && inner = inner' then None else Some scr''

  let min_pos () = Screen.min_pos !current_screen
  let max_size () = Screen.max_size !current_screen

  let is_minimized () = Raylib.is_window_minimized ()
  let is_fullscreen () = !fullscreened

  let minimize () = Raylib.minimize_window ()
  let fullscreen () =
    if not !fullscreened then
    (
      fullscreened := true;
      if not is_mac then
        Raylib.toggle_borderless_windowed ()
      else
      (
        (* On Mac, toggling to borderless windowed is too expensive *)
        let scr = !current_screen in
        let x, y = point_of_vec2 (Raylib.get_monitor_position scr) in
        let w, h = Raylib.(get_monitor_width scr, get_monitor_height scr) in
        Glfw.set_window_rect x y w h;
        Raylib.(set_window_state ConfigFlags.window_topmost);
        Glfw.set_window_kiosk_mode true;
      )
    )

  let restore () =
    if is_minimized () then Raylib.restore_window () else
    if !fullscreened then
    (
      fullscreened := false;
      if not is_mac then
      (
        Raylib.toggle_borderless_windowed ();
        (* This appers to vanish, at least on Mac *)
        Raylib.(set_window_state ConfigFlags.window_undecorated);
      )
      else
      (
        let x, y = !current_pos in
        let w, h = !current_size in
        Glfw.set_window_rect x y w h;
        Raylib.(clear_window_state ConfigFlags.window_topmost);
        Glfw.set_window_kiosk_mode false;
      )
    )

  let hide () = Raylib.(set_window_state ConfigFlags.window_hidden)
  let reveal () = Raylib.(clear_window_state ConfigFlags.window_hidden)
  let is_hidden () = Raylib.is_window_hidden ()

  let drag () =
    let b = Glfw.drag_window () in
    if b then dragging := Some (Glfw.get_window_pos (), Glfw.get_cursor_pos ());
    b

  let resize () (wmin, hmin) (wmax, hmax) ratio_opt border =
    let border' =
      match border with
      | `N -> Glfw.top
      | `S -> Glfw.bottom
      | `E -> Glfw.right
      | `W -> Glfw.left
      | `NW -> Glfw.topleft
      | `NE -> Glfw.topright
      | `SW -> Glfw.bottomleft
      | `SE -> Glfw.bottomright
    in
    Glfw.set_window_size_limits wmin hmin wmax hmax;
    let w, h =
      match ratio_opt with
      | Some ratio -> int_of_float (ratio *. 8192.0), 8192
      | None -> -1, -1
    in
    Glfw.set_window_aspect_ratio h w;
    let b = Glfw.resize_window border' in
    if b then dragging := Some (Glfw.get_window_pos (), Glfw.get_cursor_pos ());
    b

  let scale () = !Screen.scale
  let rescale () dx dy =
    assert (not !in_frame);
    let x, y = !Screen.scale in
    Screen.scale := max 1 (x + dx), max 1 (y + dy)

  let fps () = Raylib.get_fps ()
  let set_fps () n = Raylib.set_target_fps n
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

let rec color = function
  | `Blank -> Raylib.Color.blank
  | `Black -> Raylib.Color.black
  | `White -> Raylib.Color.white
  | `Red -> Raylib.Color.red
  | `Orange -> Raylib.Color.orange
  | `Yellow -> Raylib.Color.yellow
  | `Green -> Raylib.Color.green
  | `Blue -> Raylib.Color.blue
  | `Gray n -> Raylib.Color.create n n n 0xff
  | `RGB x ->
    Raylib.Color.create (x lsr 16 land 0xff) (x lsr 8 land 0xff) (x land 0xff) 0xff
  | `Trans (col, x) ->
    let c = color col in
    let r, g, b, a = Raylib.Color.(r c, g c, b c, a c) in
    Raylib.Color.create r g b (x * a / 0xff)

module Color =
struct
  let darken f col =
    let c = color col in
    let r, g, b, a = Raylib.Color.(r c, g c, b c, a c) in
    let r', g', b' = f * r / 0x100, f * g / 0x100, f * b / 0x100 in
    let col' = `RGB (r' lsl 16 + g' lsl 8 + b') in
    if a = 0xff then col' else `Trans (col', a)

  let mix col1 col2 =
    let c1, c2 = color col1, color col2 in
    let mix f = (f c1 + f c2) / 2 in
    let c = Raylib.Color.(create (mix r) (mix g) (mix b) (mix a)) in
    let col = `RGB Raylib.Color.(r c lsl 16 + g c lsl 8 + b c) in
    Raylib.Color.(if a c = 0xff then col else `Trans (col, a c))
end


(* Fonts *)

type font = {font : Raylib.Font.t; shader : Raylib.Shader.t option}

module Font =
struct
  let vertex_glsl =
  {|
    #version 330

    in vec3 vertexPosition;
    in vec2 vertexTexCoord;
    in vec4 vertexColor;
    out vec2 fragTexCoord;
    out vec4 fragColor;

    uniform mat4 mvp;
    void main()
    {
      fragTexCoord = vertexTexCoord;
      fragColor = vertexColor;
      gl_Position = mvp*vec4(vertexPosition, 1.0);
    }
  |}

  let frag_glsl = Printf.sprintf
  {|
    #version 330

    // Input vertex attributes
    in vec2 fragTexCoord;
    in vec4 fragColor;

    // Input uniform values
    uniform sampler2D texture0;
    uniform vec4 colDiffuse;

    // Output fragment color
    out vec4 finalColor;

    void main()
    {
      float distOutline = texture(texture0, fragTexCoord).a - %.2f;
      float distChange = length(vec2(dFdx(distOutline), dFdy(distOutline)));
      float alpha = smoothstep(-distChange, distChange, distOutline);
      finalColor = vec4(fragColor.rgb, fragColor.a * alpha);
    }
  |}

  let shader dist =
    lazy (Raylib.load_shader_from_memory vertex_glsl (frag_glsl dist))
  let shader_s = shader 0.45
  let shader_l = shader 0.47

  let load () path min max size sdf =
    let size =
      Screen.sy size * int_of_float Raylib.(Vector2.y (get_window_scale_dpi ())) in
    if sdf then
    (
      (* https://github.com/raysan5/raylib/blob/master/examples/text/text_font_sdf.c *)
      Raylib.(set_trace_log_level TraceLogLevel.Error);  (* suppress warnings *)
      let font = Ctypes.make Raylib.Font.t in
      Raylib.Font.set_base_size font size;
      let data = File.load `Bin path in
      let null_arr = Ctypes.(CArray.from_ptr (from_voidp int null) max) in
      let glyphs = Raylib.load_font_data data size null_arr Raylib.FontType.Sdf in
      Raylib.Font.set_glyphs font glyphs;

      let atlas, recs = Raylib.gen_image_font_atlas glyphs size 0 1 in
      Raylib.(set_trace_log_level TraceLogLevel.Warning);
      Raylib.Font.set_texture font (Raylib.load_texture_from_image atlas);
      Raylib.Font.set_recs font (Ctypes.CArray.start recs);
      Raylib.unload_image atlas;

      let shader = if size <= 10 then shader_s else shader_l in
      Raylib.set_texture_filter (Raylib.Font.texture font)
        Raylib.TextureFilter.Bilinear;
      {font; shader = Some (Lazy.force shader)}
    )
    else
    (
      let glyphs = Ctypes.(CArray.make int (max - min)) in
      for i = min to max - 1 do Ctypes.CArray.set glyphs (i - min) i done;
      Raylib.(set_trace_log_level TraceLogLevel.Error);  (* suppress warnings *)
      let font = Raylib.load_font_ex path size (Some glyphs) in
      Raylib.(set_trace_log_level TraceLogLevel.Warning);
      (*Raylib.(set_texture_filter (Font.texture font) TextureFilter.Bilinear);*)
      {font; shader = None}
    )
end


(* Image *)

type image = Raylib.Texture.t

module Image =
struct
  type raw = Raylib.Image.t
  type prepared = image

  let load_raw' path = Raylib.load_image path

  let mime_prefix = "image/"
  let load_raw_from_memory' mime data =
    if not (String.starts_with ~prefix: mime_prefix mime) then
      failwith "Image.load_from_memory";
    let ext = "." ^ String.drop_first (String.length mime_prefix) mime in
    let raw = Raylib.load_image_from_memory ext data (String.length data) in
    ignore (Raylib.Image.format raw);  (* force exception on load failure *)
    raw

  let extract img x y w h =
    Raylib.image_from_image img
      (Raylib.Rectangle.create (float x) (float y) (float w) (float h))

  let finalise_textures = Atomic.make []
  let finalise_images = Atomic.make []

  let _ = after_frame_start :=
    (fun () ->
      List.iter Raylib.unload_texture (Atomic.exchange finalise_textures []);
      List.iter Raylib.unload_image (Atomic.exchange finalise_images []);
    ) :: !after_frame_start

  let rec finaliser a x =
    let xs = Atomic.get a in
    if not (Atomic.compare_and_set a xs (x::xs)) then finaliser a x

  let finalise raw =
    Gc.finalise (finaliser finalise_images) raw;
    raw

  let prepare () raw =
    let img = Raylib.load_texture_from_image raw in
    Raylib.set_texture_filter img Raylib.TextureFilter.Bilinear;
    Gc.finalise (finaliser finalise_textures) img;
    img

  let prepare' raw' =
    let img = prepare () raw' in
    Raylib.unload_image raw';
    img

  let load_raw path = finalise (load_raw' path)
  let load_raw_from_memory mime data = finalise (load_raw_from_memory' mime data)

  let load () path = prepare' (load_raw' path)
  let load_from_memory () mime data = prepare' (load_raw_from_memory' mime data)

  let size img = Raylib.Texture.(width img, height img)
end


(* Drawing *)

module Buffer =
struct
  let needed_scale () =
    mul (Window.scale ()) (point_of_vec2 (Raylib.get_window_scale_dpi ()))

  let create () w h =
    let sx, sy = needed_scale () in
    let w, h = w * sx, h * sy in
    let buf = Raylib.load_render_texture w h in
    (* Override texture format to not use alpha channel;
     * necessary to make text fades work for inverted text *)
(* This segfaults, reallocate texture instead
    let id = Raylib.Texture.id (Raylib.RenderTexture.texture buf) in
    let format = Raylib.PixelFormat.Uncompressed_r8g8b8 in
    Raylib.Rlgl.update_texture id 0 0 w h format Ctypes.null;
*)
    Raylib.unload_texture (Raylib.RenderTexture.texture buf);
    let format = Raylib.PixelFormat.Uncompressed_r8g8b8 in
    let id = Raylib.Rlgl.load_texture Ctypes.null w h format 1 in
    let tex' = Raylib.Texture.create id w h 1 format in
    Raylib.RenderTexture.set_texture buf tex';
    (* Mirror Raylib LoadRenderTexture: *)
    Raylib.Rlgl.framebuffer_attach (Raylib.RenderTexture.id buf) id
      Raylib.Rlgl.FramebufferAttachType.Color_channel0
      Raylib.Rlgl.FramebufferAttachTextureType.Texture2d 0;
    {texture = buf; scale = sx, sy}

  let dispose buf =
    (* Raylib bug: For some strange reason, on Windows this seems necessary,
     * otherwise the current render batch is lost (e.g. while resizing UI). *)
    Raylib.Rlgl.draw_render_batch_active ();
    Raylib.unload_render_texture buf.texture

  let size buf =
    let w, h = Image.size (Raylib.RenderTexture.texture buf.texture) in
    w / fst buf.scale, h / snd buf.scale

  let scale buf = buf.scale
end


module Draw =
struct
  let frame = ref 0
  let current_scale = ref (-1, -1)
  let current_clip = ref None
  let current_shader = ref None

  let unclipped f x =
    (* Ensure well-nesting *)
    Option.iter (fun _ -> Raylib.end_scissor_mode ()) !current_clip;
    f x;
    Option.iter (fun (x, y, w, h) -> Raylib.begin_scissor_mode x y w h)
      !current_clip

  let shader shader_opt =  (* minimize shader changes by doing them lazily *)
    (match !current_shader, shader_opt with
    | None, None -> ()
    | None, Some shader -> unclipped Raylib.begin_shader_mode shader
    | Some _, None -> unclipped Raylib.end_shader_mode ()
    | Some shader_old, Some shader_new ->
      if shader_old != shader_new then
        unclipped (fun _ ->
          Raylib.end_shader_mode (); Raylib.begin_shader_mode shader_new
        ) ()
    );
    current_shader := shader_opt

  let buffered () buf =
    assert (!current_clip = None);
    shader None;
    if !current_scale <> (-1, -1) then raylib_end_mode_2d_scale ();
    Raylib.begin_texture_mode buf.texture;
    (* Manual adjustment for High DPI scaling is needed *)
    current_scale := Screen.sxy (point_of_vec2 (Raylib.get_window_scale_dpi ()));
    raylib_begin_mode_2d_scale (fst !current_scale) (snd !current_scale)

  let unbuffered () =
    assert (!current_clip = None);
    shader None;
    raylib_end_mode_2d_scale ();
    Raylib.end_texture_mode ();
    if !current_scale <> (-1, -1) then
    (
      current_scale := Window.scale ();
      raylib_begin_mode_2d_scale (fst !current_scale) (snd !current_scale);
    )

  let start' f c =
    assert (!current_clip = None);
    assert (!current_scale = (-1, -1));
    incr frame;
    List.iter (fun f -> f ()) (List.rev !before_frame_start);
    f ();
    Raylib.clear_background (color c);
(* TODO: Raylib OCaml is missing set_blend_factors_separate
    Raylib.(begin_blend_mode BlendMode.Custom_separate);
    let rl_func_add = 0x8006 in
    let rl_max = 0x8008 in
    Raylib.Rlgl.set_blend_factors_separate 1 1 1 1 rl_func_add rl_max;
*)
    List.iter (fun f -> f ()) (List.rev !after_frame_start)

  let start () c =
    Window.current_buffer := None;
    start' (fun () ->
      Raylib.begin_drawing ();
      current_scale := Window.scale ();
      raylib_begin_mode_2d_scale (fst !current_scale) (snd !current_scale);
    ) c

  let start_buffered () c buf =
    Window.current_buffer := Some buf;
    start' (fun () -> buffered () buf) c

  let finish' f =
    assert (!current_clip = None);
    List.iter (fun f -> f ()) (List.rev !before_frame_finish);
    shader None;
    current_scale := (-1, -1);
    f ();
    List.iter (fun f -> f ()) (List.rev !after_frame_finish);
    Window.update_screen ()

  let finish () =
    finish' (fun () ->
      raylib_end_mode_2d_scale ();
      Raylib.end_drawing ();
    )

  let finish_buffered () =
    finish' unbuffered

  let clip () x y w h =
    assert (!current_clip = None);
    let sx, sy = !current_scale in
    let (x, y, w, h) as r = x*sx, y*sy, w*sx, h*sy in
    shader None;
    current_clip := Some r;
    Raylib.begin_scissor_mode x y w h

  let unclip () =
    assert (!current_clip <> None);
    shader None;
    current_clip := None;
    Raylib.end_scissor_mode ()

  let frame () = !frame

  let fill_rect () x y w h c =
    Raylib.draw_rectangle x y w h (color c)

  let rect () x y w h c =
    Raylib.draw_rectangle_lines x y w h (color c)

  let gradient () x y w h c1 o c2 =
    (match o with
    | `Horizontal -> Raylib.draw_rectangle_gradient_h
    | `Vertical -> Raylib.draw_rectangle_gradient_v
    ) x y w h (color c1) (color c2)

  let fill_circ () x y w h c =
    Raylib.draw_ellipse (x + w/2) (y + h/2) (float w /. 2.0) (float h /. 2.0) (color c)

  let gradient_circ () x y w h c1 c2 =
    Raylib.draw_circle_gradient
      (vec2_of_point (x + w/2, y + h/2)) (float (w + h) /. 4.0) (color c1) (color c2)

  let circ () x y w h c =
    Raylib.draw_ellipse_lines (x + w/2) (y + h/2) (float w /. 2.0) (float h /. 2.0) (color c)

  let fill_ring () x y w l c =
    Raylib.draw_ring
      (vec2_of_point (x + w/2, y + w/2)) (float w /. 2.0 -. float l) (float w /. 2.0) 0.0 360.0 1 (color c)
(*  Raylib >6.0
    Raylib.draw_circle_lines_ex
      (vec2_of_point (x + w/2, y + w/2)) (float w /. 2.0) (float l) (color c)
*)

  let spline () ps w c =
    let n = Array.length ps / 2 in
    let array = Ctypes.CArray.make Raylib.Vector2.t n in
    for i = 0 to n - 1 do
      let vec = Raylib.Vector2.create ps.(2 * i) ps.(2 * i + 1) in
      Ctypes.CArray.unsafe_set array i vec;
    done;
    Raylib.draw_spline_linear (Ctypes.CArray.start array) n w (color c)

  let fill_tri () x1 y1 x2 y2 x3 y3 c =
    let vs = Array.map vec2_of_point [|x1, y1; x2, y2; x3, y3|] in
    Raylib.draw_triangle vs.(0) vs.(1) vs.(2) (color c)

  let fill_arrow () x y w h c dir =
    let vs = Array.map vec2_of_point
      (match dir with
      | `Up -> [|x + w/2, y; x, y + h; x + w, y + h|]
      | `Down -> [|x + w/2, y + h; x + w, y; x, y|]
      | `Left -> [|x, y + h/2; x + w, y + h; x + w, y|]
      | `Right -> [|x + w, y + h/2; x, y; x, y + h|]
      )
    in
    Raylib.draw_triangle vs.(0) vs.(1) vs.(2) (color c)

  let text () x y h c f s =
    shader f.shader;
    Raylib.draw_text_ex f.font s (vec2_of_point (x, y)) (float h) 1.0 (color c)

  let rotate_text () x y h a c f s =
    shader f.shader;
    let p = Raylib.Vector2.create x y in
    let o = vec2_of_point (0, 0) in
    Raylib.draw_text_pro f.font s p o a (float h) 1.0 (color c)

  let text_width () h f s : int =
    fst (point_of_vec2 (Raylib.measure_text_ex f.font s (float h) 1.0))

  let text_spacing () _h _f = 1

  let image () x y rot sc img =
    let sc = sc *. float (fst !current_scale) in
    let v = vec2_of_point (x, y) in
    shader None;
    Raylib.draw_texture_ex img v rot sc Raylib.Color.white

  let image_part () x y w h x' y' w' h' rot img =
    let r' = Raylib.Rectangle.create (float x') (float y') (float w') (float h') in
    let r = Raylib.Rectangle.create (float x) (float y) (float w) (float h) in
    let v = vec2_of_point (0, 0) in
    shader None;
    Raylib.draw_texture_pro img r' r v rot Raylib.Color.white

  let buffer () x y w h buf =
    let _, bh = Buffer.size buf in
    let bsx, bsy = buf.scale in
    let w', h' = w * bsx, - h * bsy in
    let x', y' = 0, bh * bsy + h' in
    let r' = Raylib.Rectangle.create (float x') (float y') (float w') (float h') in
    let r = Raylib.Rectangle.create (float x) (float y) (float w) (float h) in
    let v = vec2_of_point (0, 0) in
    let img = Raylib.RenderTexture.texture buf.texture in
    shader None;
    Raylib.draw_texture_pro img r' r v 0.0 Raylib.Color.white

  let _ = Window.draw_buffer := buffer
end


(* Input devices *)

type modifier = [`Shift | `Command | `Alt]
type key =
[
  | `None
  | `Char of char
  | `Local of char
  | `Num of char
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

module Mouse =
struct
  let last_win_pos = ref (0, 0) (* store to work around Raylib/Glfw not updating relative mouse pos on window move *)
  let current_pos = ref (0, 0)  (* work around Raylib mouse pos bug *)
  let last_pos = ref (0, 0)
  let last_press_pos = ref (min_int, min_int)
  let last_press_left = ref 0.0
  let last_press_right = ref 0.0
  let last_press_middle = ref 0.0
  let multi_left = ref 0
  let multi_right = ref 0
  let multi_middle = ref 0
  let is_drag_left = ref false
  let is_drag_right = ref false
  let is_drag_middle = ref false
  let next_cursor = ref Raylib.MouseCursor.Default

  let abs_pos () = Screen.uxy !current_pos
  let pos () = sub (abs_pos ()) (Window.pos ())
  let delta () = Screen.uxy (sub !current_pos !last_pos)
  let wheel () = Screen.ufxy (floats_of_vec2 (Raylib.get_mouse_wheel_move_v ()))

  let _ = Window.mouse_abs_pos := abs_pos

  let button = function
    | `Left -> Raylib.MouseButton.Left
    | `Right -> Raylib.MouseButton.Right
    | `Middle -> Raylib.MouseButton.Middle

  let is_down but = Raylib.is_mouse_button_down (button but)
  let is_pressed but = Raylib.is_mouse_button_pressed (button but)
  let is_released but = Raylib.is_mouse_button_released (button but)

  let is_double_click = function
    | `Left -> !multi_left = 2
    | `Right -> !multi_right = 2
    | `Middle -> !multi_middle = 2

  let is_triple_click = function
    | `Left -> !multi_left >= 3
    | `Right -> !multi_right >= 3
    | `Middle -> !multi_middle = 3

  let is_drag = function
    | `Left -> !is_drag_left
    | `Right -> !is_drag_right
    | `Middle -> !is_drag_middle

  let set_cursor () cursor =
    next_cursor :=
      let open Raylib.MouseCursor in
      match cursor with
      | `Default -> Default
      | `Arrow -> Arrow
      | `Busy -> Arrow  (* not supported by Raylib? *)
      | `Blocked -> Not_allowed
      | `Beam -> Ibeam
      | `Crosshair -> Crosshair
      | `Point -> Pointing_hand
      | `Resize `N_S -> Resize_ns
      | `Resize `E_W -> Resize_ew
      | `Resize `NE_SW -> Resize_nesw
      | `Resize `NW_SE -> Resize_nwse
      | `Resize `All -> Resize_all

  let _ = Window.pre_move :=
    (fun () -> Glfw.(get_window_pos (), get_cursor_pos ()))
  let _ = Window.post_move :=
    (fun (win_pos, mouse_pos) ->
      let win_pos', mouse_pos' = Glfw.(get_window_pos (), get_cursor_pos ()) in
      match win_pos' <> win_pos, mouse_pos' <> mouse_pos with
      | true, false ->
        current_pos := sub !current_pos (sub win_pos' win_pos)
      | false, true ->
        Window.(current_pos := add !current_pos (sub mouse_pos' mouse_pos))
      | _, _ -> ()
    )

  let _ = after_frame_finish :=
    (fun () ->
      if not (is_down `Left) then Window.dragging := None;
      let mouse_pos = Glfw.get_cursor_pos () in
      let win_pos = Glfw.get_window_pos () in
      (* Work around window position update throttling during drag. *)
      let mouse_pos, win_pos =
        match !Window.dragging with
        | None -> mouse_pos, win_pos
        | Some (win_start, mouse_start) ->
          let mouse_pos, win_pos =
            if is_mac then
              (* On Mac, the mouse pos is updated but the window pos isn't *)
              mouse_pos,
              add win_start (sub mouse_pos mouse_start)
            else if Sys.unix then
              (* On X11, it's the other way round *)
              add (add win_start mouse_start) (sub mouse_start mouse_pos),
              win_pos
            else
              (* On Windows, all is okay *)
              mouse_pos, win_pos
          in
          Window.current_pos := win_pos;
          mouse_start, win_pos
      in
      current_pos := add mouse_pos win_pos;

(*
      (* Work around Raylib issue: if window was moved but mouse hasn't, then
       * mouse pos is off; detect and correct by adding window delta. *)
      let mouse_pos = point_of_vec2 (Raylib.get_mouse_position ()) in
      let win_pos = point_of_vec2 (Raylib.get_window_position ()) in
      current_pos := add mouse_pos win_pos;
      let mouse_delta = point_of_vec2 (Raylib.get_mouse_delta ()) in
      let win_delta = sub win_pos !last_win_pos in
      if is_win || mouse_delta <> (0, 0) then
        last_win_pos := win_pos  (* true mouse location caught up *)
      else if not is_win && win_delta <> (0, 0) then
        current_pos := sub !current_pos win_delta;
*)

      (* Detect multi clicks *)
      let left = is_pressed `Left in
      let right = is_pressed `Right in
      let middle = is_pressed `Middle in
      if left || right || middle then
      (
        let now = Unix.gettimeofday () in
        let mx, my = !last_press_pos in
        last_press_pos := pos ();
        let mx', my' = !last_press_pos in
        let unmoved = abs (mx' - mx) < 4 && abs (my' - my) < 4 in
        if left then
        (
          if unmoved && now -. !last_press_left < 0.5 then
            incr multi_left
          else
            multi_left := 1;
          last_press_left := now;
        );
        if right then
        (
          if unmoved && now -. !last_press_right < 0.5 then
            incr multi_right
          else
            multi_right := 1;
          last_press_right := now;
        );
        if middle then
        (
          if unmoved && now -. !last_press_middle < 0.5 then
            incr multi_middle
          else
            multi_middle := 1;
          last_press_middle := now;
        )
      );

      (* Detect dragging *)
      let moved = delta () <> (0, 0) in
      if is_down `Left then
        is_drag_left := !is_drag_left || moved
      else if not (is_released `Left) then
        is_drag_left := false;
      if is_down `Right then
        is_drag_right := !is_drag_right || moved
      else if not (is_released `Right) then
        is_drag_right := false;
      if is_down `Middle then
        is_drag_middle := !is_drag_middle || moved
      else if not (is_released `Middle) then
        is_drag_middle := false;

      (* Deferred update of mouse cursor *)
      Raylib.set_mouse_cursor !next_cursor;
      next_cursor := Raylib.MouseCursor.Default;
    ) :: !after_frame_finish

  let _ = before_frame_finish :=
    (fun () ->
      last_pos := !current_pos
    ) :: !before_frame_finish
end

module Key =
struct
  let locale = Array.make 128 '\x00'

  let local c =
    let open Char in
    let c' = locale.(code c) in
    (* recheck binding in case keyboard mapping was changed *)
    if
      c' <> '\x00' &&
      match Raylib.(get_key_name (Key.of_int (code c'))) with
      | Some s -> s.[0] = c
      | None -> false
    then
      c'
    else
    (
      (* (re)initialise table lazily, since get_key_name only works after init *)
      locale.(32) <- ' ';  (* get_key_name does not like Space *)
      for k = 33 to 127 do
        match Raylib.(get_key_name (Key.of_int k)) with
        | Some s when String.length s = 1 ->
          locale.(code (Char.lowercase_ascii s.[0])) <- chr k;
          locale.(code (Char.uppercase_ascii s.[0])) <- chr k;
        | _ -> ()
        | exception _ -> ()
      done;
      locale.(code c)
    )

  let rec key = function
    | `None -> Raylib.Key.Null
    | `Char '-' -> Raylib.Key.Minus
    | `Char '+' -> Raylib.Key.Equal
    | `Char '<' -> Raylib.Key.Comma
    | `Char '>' -> Raylib.Key.Period
    | `Char c -> Raylib.Key.of_int (Char.code (Char.uppercase_ascii c))
    | `Local c -> key (`Char (local c))
    | `Arrow `Left -> Raylib.Key.Left
    | `Arrow `Right -> Raylib.Key.Right
    | `Arrow `Up -> Raylib.Key.Up
    | `Arrow `Down -> Raylib.Key.Down
    | `Page `Up -> Raylib.Key.Page_up
    | `Page `Down -> Raylib.Key.Page_down
    | `End `Up -> Raylib.Key.Home
    | `End `Down -> Raylib.Key.End
    | `Return -> Raylib.Key.Enter
    | `Enter -> Raylib.Key.Kp_enter
    | `Tab -> Raylib.Key.Tab
    | `Escape -> Raylib.Key.Escape
    | `Backspace -> Raylib.Key.Backspace
    | `Delete -> Raylib.Key.Delete
    | `Insert -> Raylib.Key.Insert
    | `Num '0' -> Raylib.Key.Kp_0
    | `Num '1' -> Raylib.Key.Kp_1
    | `Num '2' -> Raylib.Key.Kp_2
    | `Num '3' -> Raylib.Key.Kp_3
    | `Num '4' -> Raylib.Key.Kp_4
    | `Num '5' -> Raylib.Key.Kp_5
    | `Num '6' -> Raylib.Key.Kp_6
    | `Num '7' -> Raylib.Key.Kp_7
    | `Num '8' -> Raylib.Key.Kp_8
    | `Num '9' -> Raylib.Key.Kp_9
    | `Num '.' -> Raylib.Key.Kp_decimal
    | `Num '+' -> Raylib.Key.Kp_add
    | `Num '-' -> Raylib.Key.Kp_subtract
    | `Num '*' -> Raylib.Key.Kp_multiply
    | `Num '/' -> Raylib.Key.Kp_divide
    | `Num '=' -> Raylib.Key.Kp_equal
    | `F 1 -> Raylib.Key.F1
    | `F 2 -> Raylib.Key.F2
    | `F 3 -> Raylib.Key.F3
    | `F 4 -> Raylib.Key.F4
    | `F 5 -> Raylib.Key.F5
    | `F 6 -> Raylib.Key.F6
    | `F 7 -> Raylib.Key.F7
    | `F 8 -> Raylib.Key.F8
    | `F 9 -> Raylib.Key.F9
    | `F 10 -> Raylib.Key.F10
    | `F 11 -> Raylib.Key.F11
    | `F 12 -> Raylib.Key.F12
    | `Num _ | `F _ -> failwith "Api.Key.key"
    | `Shift `Left -> Raylib.Key.Left_shift
    | `Shift `Right -> Raylib.Key.Right_shift
    | `Command `Left -> Raylib.Key.(if is_mac then Left_super else Left_control)
    | `Command `Right -> Raylib.Key.(if is_mac then Right_super else Right_control)
    | `Alt `Left -> Raylib.Key.Left_alt
    | `Alt `Right -> Raylib.Key.Right_alt
    | `Caps -> Raylib.Key.Caps_lock

  let is_down k = Raylib.is_key_down (key k)
  let is_pressed k = Raylib.is_key_pressed (key k)
  let is_released k = Raylib.is_key_released (key k)
  let is_repeated k = Raylib.is_key_pressed_repeat (key k)
  let is_pressed_or_repeated k =
    Raylib.(is_key_pressed (key k) || is_key_pressed_repeat (key k))

  let shift = [`Shift `Left; `Shift `Right]
  let alt = [`Alt `Left; `Alt `Right]
  let control = [`Command `Left; `Command `Right]

  let some_down = List.exists is_down
  let is_modifier_down = function
    | `Shift -> some_down shift
    | `Alt -> some_down alt
    | `Command -> some_down control

  let all_modifiers = [|`Shift ; `Alt ; `Command|]
  let are_modifiers_down modifiers =
    Array.for_all (fun key ->
      is_modifier_down key = List.mem key modifiers
    ) all_modifiers

  let char () = Raylib.get_char_pressed ()

  (* Test string: "␣−←→↑↓⤒↟⤓↡⇤⇱⇥⇲⏎⌤⇆↹⎋⌫⌦⎀⁁⇪⇧⌥⎇⌘★" *)

  let rec name = function
    | `None -> ""
    | `Char ' ' -> "Space"  (* "␣" *)
    | `Char c as k ->
      (match Raylib.get_key_name (key k) with
      | Some s ->
        if s = "-" then "−" (* proper minus sign *) else
        if s = "=" && c = '+' then "+" (* looks nicer :) *) else
        let s' = Unicode.uppercase_utf_8 s in
        if s = Unicode.lowercase_utf_8 s' then s' else s
      | None -> ""
      )
    | `Local c -> name (`Char (local c))
    | `Arrow `Left -> "←"
    | `Arrow `Right -> "→"
    | `Arrow `Up -> "↑"
    | `Arrow `Down -> "↓"
    | `Page `Up -> "PgUp"  (* "⤒" *) (* "↟" *)
    | `Page `Down -> "PgDn"  (* "⤓" *) (* "↡" *)
    | `End `Up -> "Home"  (* "⇤" *) (* "⇱" *)
    | `End `Down -> "End"  (* "⇥" *) (* "⇲" *)
    | `Return -> "Return"  (* "⏎" *)
    | `Enter -> "Enter"  (* "⌤" *)
    | `Tab -> "Tab"  (* "⇆" *) (* "↹" *)
    | `Escape -> "Esc"  (* "⎋" *)
    | `Backspace -> "Back"  (* "⌫" *)
    | `Delete -> "Del"  (* "⌦" *)
    | `Insert -> "Ins"  (* "⎀" *) (* "⁁" *)
    | `Num c -> name (`Char c)
    | `F n -> "F" ^ string_of_int n
    | `Shift `Left -> "LShift"  (* "L⇧" *)
    | `Shift `Right -> "RShift"  (* "R⇧" *)
    | `Command `Left -> if is_mac then "LCmd" (* "L⌘" *) else "LCtrl" (* "L^" *)
    | `Command `Right -> if is_mac then "RCmd" (* "R⌘" *) else "RCtrl" (* "R^" *)
    | `Alt `Left -> if is_mac then "LOpt" (* "L⌥" *) else "LAlt" (* "L⎇" *)
    | `Alt `Right -> if is_mac then "ROpt" (* "R⌥" *) else "RAlt" (* "R⎇" *)
    | `Caps -> "Caps"  (* "⇪" *)

  let modifier_name = function
    | `Shift -> "Shift"  (* "⇧" *)
    | `Alt -> if is_mac then "Opt" (* "⌥" *) else "Alt" (* "⎇" *)
    | `Command -> if is_mac then "Cmd" (* "⌘" *) else "Ctrl" (* "^" *)
end


(* Audio *)

type sound = {music : Raylib.Music.t; format : Format.t; temp : path option; (* for UTF-8 workaround *)}
type audio_processor = float array -> unit
type audio =
{
  mutex : Mutex.t;
  mutable sound : sound;
  mutable processors : (audio_processor * Raylib_callbacks.audio_callback) list;
}

module Audio =
struct
  let silent = ref None
  let silence _ =
    match !silent with
    | Some sound -> sound
    | None ->
      let assets = File.(dir Sys.argv.(0) // "assets") in
      let music = Raylib.load_music_stream File.(assets // "silence.mp3") in  (* TODO *)
      let sound = {music; format = Format.unknown; temp = None} in
      silent := Some sound;
      sound

  let init () =
    Raylib.(set_trace_log_level TraceLogLevel.Warning);
    Raylib.init_audio_device ();
    let audio = {mutex = Mutex.create (); sound = silence (); processors = []} in

    let rec refill () =
      Mutex.protect audio.mutex (fun () ->
        if audio.sound != silence () then
          Raylib.update_music_stream audio.sound.music;
      );
      Unix.sleepf 0.01;
      refill ()
    in ignore (Domain.spawn refill);

    audio

  let load _ path =
    if not (File.exists path) then silence () else
    (* Raylib can't handle UTF-8 file paths, so copy those to temp file. *)
    (* (Raylib.load_music_stream_from_memory is broken and segfaults.) *)
    let path' =
      if not (Unicode.is_ascii path) then Storage.copy_to_temp path else path in
    let format = try Format.read path' with _ -> Format.unknown in
    let music = Raylib.load_music_stream path' in

(*
    (* Test for using (a fixed version of) load_music_stream_from_memory *)
    let file = File.load `Bin path' in
    let carray = Ctypes.CArray.of_string file in
    keep_alive := Some carray;
    let load = Foreign.foreign "LoadMusicStreamFromMemory" Ctypes.(string @-> ptr char @-> int @-> returning Raylib_types.Music.t) in
    let music = load (Filename.extension path') (Ctypes.CArray.start carray) (Ctypes.CArray.length carray) in
*)

    if Raylib.Music.ctx_type music = 0 then silence () else
    (
      let s = Raylib.Music.stream music in
      let channels = Unsigned.UInt.to_int (Raylib.AudioStream.channels s) in
      let depth = Unsigned.UInt.to_int (Raylib.AudioStream.sample_size s) in
      let rate = Unsigned.UInt.to_int (Raylib.AudioStream.sample_rate s) in
      let buf_size = rate / 10 * channels * depth / 8 in  (* 1/10th second *)
      Raylib.set_audio_stream_buffer_size_default buf_size;
      (*Raylib.Music.set_looping music false;*)  (* TODO *)
      {music; format; temp = if path' = path then None else Some path'}
    )

  let free a sound =
    assert (sound != silence ());
    Mutex.protect a.mutex (fun () ->
      Raylib.stop_music_stream sound.music;
      Raylib.unload_music_stream sound.music;
      Option.iter Storage.delete_temp sound.temp;
    )

  let play a sound =
    Mutex.protect a.mutex (fun () ->
      Raylib.play_music_stream sound.music;
      a.sound <- sound;
    )

  let stop a =
    Mutex.protect a.mutex (fun () ->
      Raylib.stop_music_stream a.sound.music;
      a.sound <- silence ();
    )

  let pause a =
    Mutex.protect a.mutex (fun () ->
      Raylib.pause_music_stream a.sound.music;
    )

  let resume a =
    Mutex.protect a.mutex (fun () ->
      Raylib.resume_music_stream a.sound.music;
      Raylib.update_music_stream a.sound.music;
    )

  let seek a t =
    Mutex.protect a.mutex (fun () ->
      if Raylib.is_music_stream_playing a.sound.music then
      (
        (* Clear buffer *)
        Raylib.stop_music_stream a.sound.music;
        Raylib.play_music_stream a.sound.music;
      );
      Raylib.seek_music_stream a.sound.music t;
      Raylib.update_music_stream a.sound.music;
    )

  let volume a x =
    Mutex.protect a.mutex (fun () ->
      Raylib.set_master_volume x;
    )

  let protect a f = Mutex.protect a.mutex (fun () -> f a.sound.music)
  let is_playing a = protect a Raylib.is_music_stream_playing
  let length a = protect a Raylib.get_music_time_length
  let played a = protect a Raylib.get_music_time_played

  let channels _ sound = sound.format.channels
  let rate _ sound = sound.format.rate
  let depth _ sound = sound.format.depth
  let bitrate _ sound = sound.format.bitrate

  type processor = audio_processor

  let add_processor a f =
    Mutex.protect a.mutex (fun () ->
      let f' ptr n =
        let len = Unsigned.UInt.to_int n in
        let ptr' = Ctypes.from_voidp Ctypes.float ptr in
        f (Array.init len (fun i ->
          let l = Ctypes.(!@(ptr' +@ 2 * i)) in
          let r = Ctypes.(!@(ptr' +@ 2 * i +@ 1)) in
          (l +. r) /. 2.0
        ))
      in
      a.processors <- (f, f') :: a.processors;
      Raylib_callbacks.attach_audio_mixed_processor f';
    )

  let remove_processor a f =
    Mutex.protect a.mutex (fun () ->
      Option.iter (fun f' ->
        Raylib_callbacks.detach_audio_mixed_processor f';
        a.processors <- List.remove_assq f a.processors;
      ) (List.assq_opt f a.processors)
    )

  let remove_all_processors a =
    Mutex.protect a.mutex (fun () ->
      List.iter (fun (_, f') ->
        Raylib_callbacks.detach_audio_mixed_processor f'
      ) a.processors;
      a.processors <- [];
    )
end


(* Files *)

module Files =
struct
  let paths = ref []

  let dropped () =
    if !paths <> [] then !paths else
    if not (Raylib.is_file_dropped ()) then [] else
    let list = Raylib.load_dropped_files () in
    paths := Raylib.FilePathList.files list;
    Raylib.unload_dropped_files list;
    !paths

  let _ = before_frame_finish := (fun () -> paths := []) :: !before_frame_finish
end


(* Clipboard *)

module Clipboard =
struct
  let write () s = Raylib.set_clipboard_text s

  let read () =
    Raylib.(set_trace_log_level TraceLogLevel.Error);
    let s = Raylib.get_clipboard_text () in
    Raylib.(set_trace_log_level TraceLogLevel.Warning);
    s
end


(* Web *)

module Web =
struct
  let browse url = ignore (Domain.spawn (fun () -> Raylib.open_url url))
end
