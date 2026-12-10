(* Unicode Helpers *)

let rec is_ascii' s i =
  i = String.length s || s.[i] < '\x80' && is_ascii' s (i + 1)

let is_ascii s = is_ascii' s 0


let is_con c = Char.code c land 0xc0 = 0x80

let rec is_utf8' s i =
  let len = String.length s in
  i = len ||
  if s.[i] < '\x80' then
    is_utf8' s (i + 1)
  else if s.[i] < '\xc0' then
    false
  else if s.[i] < '\xe0' then
    len > i + 1 && is_con s.[i + 1] &&
    is_utf8' s (i + 2)
  else if s.[i] < '\xf0' then
    len > i + 2 && is_con s.[i + 1] && is_con s.[i + 2] &&
    is_utf8' s (i + 3)
  else if s.[i] < '\xf8' then
    len > i + 3 && is_con s.[i + 1] && is_con s.[i + 2] && is_con s.[i + 3] &&
    is_utf8' s (i + 4)
  else
    false

let is_utf8 s = is_utf8' s 0


let rec utf8_code_length_from s i =
  if i = String.length s then 0 else utf8_code_length_from' s (i + 1) 1
and utf8_code_length_from' s i n =
  if i = String.length s || not (is_con s.[i]) then n else
  utf8_code_length_from' s (i + 1) (n + 1)

let rec utf8_length' s i n =
  if i = String.length s then n else
  utf8_length' s (i + 1) (if is_con s.[i] then n else n + 1)

let utf8_length s = utf8_length' s 0 0


let has_utf16_bom s =
  String.length s >= 2 &&
  (s.[0] = '\xff' && s.[1] = '\xfe' || s.[0] = '\xfe' && s.[1] = '\xff')

let little_endian b1 b2 = b1 + 256 * b2
let big_endian b1 b2 = 256 * b1 + b2

(* fairly dumb, doesn't handle supplementary planes *)
let transcode_utf16 s =
  let endian =
    if has_utf16_bom s && s.[0] = '\xfe' then big_endian else little_endian in
  let len = String.length s in
  let buf = Buffer.create len in
  let i = ref 0 in
  while !i < len - 1 do
    let c = endian (Char.code s.[!i]) (Char.code s.[!i + 1]) in
    if c < 0x80 then
      Buffer.add_char buf (Char.chr c)
    else if c < 0x800 then
    (
      Buffer.add_char buf (Char.chr (0xc0 lor (c lsr 6)));
      Buffer.add_char buf (Char.chr (0x80 lor (c land 0x3f)))
    )
    else if c <> 0xfeff then
    (
      Buffer.add_char buf (Char.chr (0xe0 lor (c lsr 12)));
      Buffer.add_char buf (Char.chr (0x80 lor ((c lsr 6) land 0x3f)));
      Buffer.add_char buf (Char.chr (0x80 lor (c land 0x3f)))
    );
    i := !i + 2
  done;
  Buffer.contents buf


let asciify s =
  let len = String.length s in
  let buf = Buffer.create len in
  let i = ref 0 in
  while !i < len do
    let c = Char.code s.[!i] in
    if 0x20 < c && c < 0x80 then
      Buffer.add_char buf s.[!i]
    else
      Buffer.add_string buf ("%" ^ Printf.sprintf "%02x" c);
    incr i
  done;
  Buffer.contents buf


(*
module UCol = Camomile.UCol.Make (Camomile.UTF8)
module UCase = Camomile.CaseMap.Make (Camomile.UTF8)
module UNorm = Camomile.UNF.Make (Camomile.UTF8)

let normalize_utf_8 s = UNorm.nfc s
let casefold_utf_8 s = UCase.casefolding s
let sort_key_utf_8 s = UCol.sort_key ~prec: `Primary s
let compare_utf_8 s1 s2 = UCol.compare ~prec: `Primary s1 s2
(*
let contains_utf_8 ~inner s =
  try ignore (UCol.search ~prec: `Primary s inner 0); true with Not_found -> false
*)
*)

(*
let normalize_utf_8 s = Uunf_string.normalize_utf_8 `NFC s
*)

(* Adopted from Confero.Sort_key, but ignoring everything but primary weight *)
module Search_key =
struct
  open Confero

  let decode_uutf ?(encoding = `UTF_8) source =
    let decoder = Uutf.decoder ~encoding source in
    let rec loop () =
      (match Uutf.decode decoder with
       | `Await -> failwith "Bad source"
       | `Uchar och -> Seq.Cons (och, loop)
       | `End -> Seq.Nil
       | `Malformed msg -> failwith msg)
    in
    loop

  let map_uunf form =
    let uunf = Uunf.create form in
    let rec loop iseq = function
     | `Await ->
        (match iseq () with
         | Seq.Nil -> loop iseq (Uunf.add uunf `End)
         | Seq.Cons (ich, iseq') -> loop iseq' (Uunf.add uunf (`Uchar ich)))
     | `Uchar och -> Seq.Cons (och, fun () -> loop iseq (Uunf.add uunf `Await))
     | `End -> Seq.Nil
    in
    fun iseq () -> loop iseq (Uunf.add uunf `Await)

  let of_collation_elements ces =
    let ces = Array.of_seq ces in
    let buf = Buffer.create 256 in
    let add ce = Collation_element.add_to_buffer ce 0 buf in
    Array.iter add ces;
    Buffer.contents buf

  let of_uchar_seq ~mapping useq = useq
    |> map_uunf `NFD
    |> Collation_mapping.run mapping
    |> of_collation_elements

  let of_string ?encoding ~mapping s =
    decode_uutf ?encoding (`String s) |> of_uchar_seq ~mapping
end

let mapping = Confero_ducet.mapping


(* Gracefully fail on invalid UTF-8 *)
let rec search_key_utf_8 s =
  try Search_key.of_string ~mapping s with Failure _ ->
    search_key_utf_8 (String.escaped s)

let rec sort_key_utf_8 s =
  try (Confero.Sort_key.of_string ~mapping s :> string) with Failure _ ->
    sort_key_utf_8 (String.escaped s)

let rec compare_utf_8 s1 s2 =
  try Confero.collate ~mapping s1 s2 with Failure _ ->
    compare_utf_8 (String.escaped s1) (String.escaped s2)


let cmap_utf_8 cmap s =
  let rec loop buf s i max =
    if i > max then Buffer.contents buf else
    let dec = String.get_utf_8_uchar s i in
    let u = Uchar.utf_decode_uchar dec in
    begin match cmap u with
    | `Self -> Buffer.add_utf_8_uchar buf u
    | `Uchars us -> List.iter (Buffer.add_utf_8_uchar buf) us
    end;
    loop buf s (i + Uchar.utf_decode_length dec) max
  in
  let buf = Buffer.create (String.length s * 2) in
  loop buf s 0 (String.length s - 1)

let lowercase_utf_8 s = cmap_utf_8 Uucp.Case.Map.to_lower s
let uppercase_utf_8 s = cmap_utf_8 Uucp.Case.Map.to_upper s


(* Adopted from https://erratique.ch/software/uucp/doc/Uucp/Case/index.html#caselesseq *)
let casefold_utf_8 s =
  let buf = Buffer.create (String.length s * 3) in
  let normalizer = Uunf.create `NFD in
  let rec add v = match Uunf.add normalizer v with
  | `Await | `End -> ()
  | `Uchar u ->
    match Uucp.Case.Nfkc_fold.fold u with
    | `Self -> Buffer.add_utf_8_uchar buf u; add `Await
    | `Uchars us -> List.iter (Buffer.add_utf_8_uchar buf) us; add `Await
  in
  let rec loop i max =
    if i > max then (add `End; Buffer.contents buf) else
    let dec = String.get_utf_8_uchar s i in
    add (`Uchar (Uchar.utf_decode_uchar dec));
    loop (i + Uchar.utf_decode_length dec) max
  in
  loop 0 (String.length s - 1)


let includes_utf_8 = String.includes

let includes_utf_8_caseless ~affix s =
  includes_utf_8 ~affix: (casefold_utf_8 affix) (casefold_utf_8 s)

let includes_utf_8_diacriticless ~affix s =
  includes_utf_8 ~affix: (search_key_utf_8 affix) (search_key_utf_8 s)
