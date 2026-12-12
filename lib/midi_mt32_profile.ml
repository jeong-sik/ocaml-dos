(* What a control ROM fixes about the MT-32's memory. See
   midi_mt32_profile.mli. Sizes follow Munt (mt32emu/src, f5b968c):
   Structures.h:46-168. *)

let parts = 8
let part_count = parts + 1
let common_size = 14
let partial_size = 58
let partials = 4
let timbre_size = common_size + (partials * partial_size)
let padded_timbre = 256
let rhythm_keys = 85
let key_size = 4
let patch_max_size = 16
let system_max_size = 23
let programs_max = 127

(* A patch names timbre group * 64 + number; these keep it on one of the
   256 timbres. *)
let group_cell = 0
let number_cell = 1
let group_max = 3
let number_max = 63

type t = {
  rhythm_setup : string;
  reserve : string;
  pan : string;
  programs : string;
  rhythm_max : string;
  patch_max : string;
  system_max : string;
  timbre_max : string;
}

type error =
  | Length of { table : string; length : int; expected : int }
  | Program_outside of { part : int; program : int }
  | Patch_maximum of { cell : int; value : int }

let error_message = function
  | Length { table; length; expected } -> Printf.sprintf "%s of %d bytes; %d expected" table length expected
  | Program_outside { part; program } -> Printf.sprintf "part %d starts on program %d; 0-127 expected" (part + 1) program
  | Patch_maximum { cell; value } -> Printf.sprintf "patch maximum %d in cell %d lets a patch name no timbre" value cell

let ( let* ) = Result.bind

let sized table s expected =
  if String.length s = expected then Ok () else Error (Length { table; length = String.length s; expected })

let first_error f s =
  let rec go i = if i >= String.length s then Ok () else match f i (Char.code s.[i]) with Ok () -> go (i + 1) | e -> e in
  go 0

let make ~rhythm_setup ~reserve ~pan ~programs ~rhythm_max ~patch_max ~system_max ~timbre_max =
  let* () = sized "rhythm setup" rhythm_setup (rhythm_keys * key_size) in
  let* () = sized "partial reserve" reserve part_count in
  let* () = sized "pan defaults" pan part_count in
  let* () = sized "program defaults" programs parts in
  let* () = sized "rhythm maxima" rhythm_max key_size in
  let* () = sized "patch maxima" patch_max patch_max_size in
  let* () = sized "system maxima" system_max system_max_size in
  let* () = sized "timbre maxima" timbre_max (common_size + partial_size) in
  let* () =
    first_error
      (fun part program -> if program > programs_max then Error (Program_outside { part; program }) else Ok ())
      programs
  in
  let* () =
    first_error
      (fun cell value ->
        if (cell = group_cell && value > group_max) || (cell = number_cell && value > number_max) then
          Error (Patch_maximum { cell; value })
        else Ok ())
      patch_max
  in
  Ok { rhythm_setup; reserve; pan; programs; rhythm_max; patch_max; system_max; timbre_max }

let equal (a : t) b = a = b

let timbre_cell_max t k =
  if k < common_size then Char.code t.timbre_max.[k]
  else if k < timbre_size then Char.code t.timbre_max.[common_size + ((k - common_size) mod partial_size)]
  else 0

(* ---------- snapshot ---------- *)

module Io = Midi_state_io

let tables t =
  [ t.rhythm_setup; t.reserve; t.pan; t.programs; t.rhythm_max; t.patch_max; t.system_max; t.timbre_max ]

let save (o : Io.sink) t = List.iter o.put_string (tables t)

let load (i : Io.source) =
  let get = i.get_string in
  (* in the order [tables] lists them *)
  let rhythm_setup = get () in
  let reserve = get () in
  let pan = get () in
  let programs = get () in
  let rhythm_max = get () in
  let patch_max = get () in
  let system_max = get () in
  let timbre_max = get () in
  match make ~rhythm_setup ~reserve ~pan ~programs ~rhythm_max ~patch_max ~system_max ~timbre_max with
  | Ok t -> t
  | Error e -> i.fail ("MT-32 profile: " ^ error_message e)
