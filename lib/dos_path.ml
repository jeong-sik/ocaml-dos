(* DOS names, parsed once where the guest hands them over. See dos_path.mli. *)

type t = string list
type error = Bad_drive | Bad_name | Bad_last_name | Above_root

let root = []
let base_len = 8
let ext_len = 3
let separator = '\\'

let is_separator c = c = '\\' || c = '/'

(* A name may not hold these; everything else from 0x21 up, the bytes from
   0x80 included, is allowed. *)
let forbidden = "\"*+,/:;<=>?[\\]|"

let name_char c = Char.code c > 0x20 && not (String.contains forbidden c)
let wild_char c = name_char c || c = '?' || c = '*'

(* MS-DOS 4.0 FCB.ASM NameTrans sets SpaceFlag, with the comment "We must
   allow spaces in pathnames": after its first character a component may
   hold spaces, in the name and in the extension. The first character may
   not be one: the name would be empty and CopyComponent fails. A space
   inside is an ordinary character and a name made of one is a name. *)
let inner_char ok c = c = ' ' || ok c

let truncate n s = if String.length s > n then String.sub s 0 n else s

(* SEARCH.ASM PackName drops the spaces at the end of the name and of the
   extension: [INFO.CC1   ] and [INFO.CC1] are one file, and so are [A  .TXT]
   and [A.TXT]. *)
let trim_end s =
  let n = ref (String.length s) in
  while !n > 0 && s.[!n - 1] = ' ' do decr n done;
  String.sub s 0 !n

(* One component, upper-cased and cut to 8.3. [ok] says which characters
   it may hold; [None] when it is not a name. MUSTGETWORD keeps reading past the 8th character of the name
   and the 3rd of the extension and drops what it reads, then PackName trims:
   the cut comes first. *)
let component ~ok raw =
  let s = String.uppercase_ascii raw in
  let canonical b e =
    let b = trim_end (truncate base_len b) and e = trim_end (truncate ext_len e) in
    if e = "" then b else b ^ "." ^ e
  in
  if s = "" || s.[0] = ' ' || not (String.for_all (fun c -> c = '.' || inner_char ok c) s) then None
  else
    match String.split_on_char '.' s with
    | [ b ] when b <> "" -> Some (canonical b "")
    | [ b; e ] when b <> "" -> Some (canonical b e)
    | _ -> None

(* The drive prefix, and whether the rest starts at the root. *)
let split_drive s =
  let n = String.length s in
  if n >= 2 && s.[1] = ':' then
    if Char.uppercase_ascii s.[0] = 'C' then Ok (String.sub s 2 (n - 2)) else Error Bad_drive
  else Ok s

(* Walk the components from [start]. The path is built reversed, so [..]
   drops its head. [bad_last] is the error when the last of [parts] is not
   a name. *)
let walk ~bad_last start parts =
  let rec go acc = function
    | [] -> Ok (List.rev acc)
    | "." :: rest -> go acc rest
    | ".." :: rest -> (match acc with [] -> Error Above_root | _ :: up -> go up rest)
    | raw :: rest ->
      (match component ~ok:name_char raw with
       | Some c -> go (c :: acc) rest
       | None -> Error (if rest = [] then bad_last else Bad_name))
  in
  go (List.rev start) parts

let ( let* ) = Result.bind

(* The components of [s] after its drive, and where they start. [""] is not
   a name; a lone separator is the root. MS-DOS 4.0 MACRO2.ASM TransPath
   reads two separators in front as a network name (\\SERVER), and this
   machine has no network. Canonicalize copies one separator between
   components and skips the rest (CanonPathLoop), so [A\\B] is [A\B]. A
   separator at the end leaves no name. *)
let start_and_parts ~cwd s =
  let* rest = split_drive s in
  if rest = "" then Error Bad_last_name
  else
    let n = String.length rest in
    let absolute = n > 0 && is_separator rest.[0] in
    let network = absolute && n > 1 && is_separator rest.[1] in
    let body = if absolute then String.sub rest 1 (n - 1) else rest in
    let parts =
      if body = "" then []
      else String.split_on_char separator (String.map (fun c -> if c = '/' then separator else c) body)
    in
    match List.rev parts with
    | "" :: _ -> Error Bad_name
    | _ when network -> Error Bad_name
    | _ -> Ok ((if absolute then root else cwd), List.filter (( <> ) "") parts)

let parse ~cwd s =
  let* start, parts = start_and_parts ~cwd s in
  walk ~bad_last:Bad_last_name start parts

let parse_pattern ~cwd s =
  let* start, parts = start_and_parts ~cwd s in
  match List.rev parts with
  | [] -> Error Bad_last_name
  | last :: dirs_rev ->
    let* dir = walk ~bad_last:Bad_name start (List.rev dirs_rev) in
    let pattern = String.uppercase_ascii last in
    if pattern <> "" && pattern.[0] <> ' ' && String.for_all (fun c -> c = '.' || inner_char wild_char c) pattern
    then Ok (dir, pattern)
    else Error Bad_last_name

let key t = String.concat (String.make 1 separator) t

let of_key k =
  if k = "" then Some root
  else
    let parts = String.split_on_char separator k in
    match walk ~bad_last:Bad_last_name root parts with
    | Ok p when key p = k -> Some p
    | Ok _ | Error _ -> None

let parent t = match List.rev t with [] -> None | _ :: up -> Some (List.rev up)
let base t = match List.rev t with [] -> None | last :: _ -> Some last

let is_within ~dir t =
  let rec prefix a b =
    match a, b with
    | [], _ -> true
    | x :: a', y :: b' -> x = y && prefix a' b'
    | _ :: _, [] -> false
  in
  prefix dir t
