(* Pop-up Menu *)

type time = float

type menu =
{
  mutable hscroll : int;
  mutable vscroll : int;
  items : Ui.menu_entry iarray;
  op : int -> unit;
}

type zoom =
  | Current
  | Track of Data.track
  | Album of Data.album

type custom =
{
  section : int option;
  name : Edit.t;
  expr : Edit.t;
  valid : string -> bool;
  ok : string -> string -> unit;
  cancel : unit -> unit;
}

type t =
{
  mutable kind : [`Menu of menu | `Zoom of zoom | `Custom of custom] option;
  mutable fullscreen : bool;
  mutable volume_change : time;
}


(* Constructors *)

let make () =
  {
    kind = None;
    fullscreen = false;
    volume_change = 0.0;
  }


(* Accessors *)

let clear pop =
  pop.kind <- None;
  pop.fullscreen <- false;
  pop.volume_change <- 0.0

let set_menu pop items op =
  pop.kind <- Some (`Menu {hscroll = 0; vscroll = 0; items; op});
  pop.fullscreen <- false

let set_zoom pop zoom =
  pop.kind <- Some (`Zoom zoom);
  pop.fullscreen <- false

let set_custom pop section l s valid ok cancel =
  let name = Edit.make_with 100 l in
  let expr = Edit.make_with 100 s in
  Edit.focus (if l = "" then name else expr);
  Edit.move_end name;
  Edit.move_end expr;
  pop.kind <- Some (`Custom {section; name; expr; valid; ok; cancel});
  pop.fullscreen <- false

let fullscreen pop b = pop.fullscreen <- b
let volume_change pop t = pop.volume_change <- t


(* Validation *)

type error = string

let check msg b = if b then [] else [msg]

let ok pop =
  List.concat (Option.to_list (Option.map (function
    | `Menu _menu -> check "menu not fullscreen" (not pop.fullscreen)
    | `Zoom _zoom -> []
    | `Custom _custom -> check "custom not fullscreen" (not pop.fullscreen)
  ) pop.kind)) @
  []


(* Focus *)

let foci pop =
  match pop.kind with
  | None  | Some (`Menu _ | `Zoom _) -> []
  | Some (`Custom custom) -> [custom.name; custom.expr]

let defocus pop =
  List.iter Edit.defocus (foci pop)


(* Persistence *)

let print_state pop =
  let open Text.Print in
  record (fun _pop -> []) pop

let print_menu menu =
  let open Text.Print in
  record (fun menu -> [
    "hscroll", nat menu.hscroll;
    "vscroll", nat menu.vscroll;
    "items", nat (Iarray.length menu.items);
  ]) menu

let print_zoom zoom =
  let open Text.Print in
  variant (function
    | Current -> "current", unit ()
    | Track track -> "track", string track.path
    | Album album -> "album", string album.path
  ) zoom

let print_custom cus =
  let open Text.Print in
  record (fun menu -> [
    "name", string cus.name.text;
    "expr", string cus.expr.text;
  ]) cus

let print_intern pop =
  let open Text.Print in
  print_state pop @@@
  record (fun pop -> [
    "kind", option (variant (function
      | `Menu menu -> "menu", print_menu menu
      | `Zoom zoom -> "zoom", print_zoom zoom
      | `Custom custom -> "custom", print_custom custom
    )) pop.kind
  ]) pop

let parse_state _pop =
  let open Text.Parse in
  record (fun _ -> ())
