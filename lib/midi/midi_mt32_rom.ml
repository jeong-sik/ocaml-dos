(* MT-32 ROMs. See midi_mt32_rom.mli. *)

type model = Mt32 | Cm32l
type bank = { at : int; offset : int; compressed : bool }
type rhythm_count = Thirty | Sixty_four

type map = {
  pcm_table : int;
  pcm_count : int;
  bank_a : bank;
  bank_b : bank;
  rhythm_bank : int;
  rhythm_timbres : rhythm_count;
  rhythm_keys : int;
  reserve : int;
  pan : int;
  programs : int;
  rhythm_max : int;
  patch_max : int;
  system_max : int;
  timbre_max : int;
}

type control = { name : string; model : model; map : map }
type known = { controls : (string * control) list; pcms : (string * model) list }
type rom = Control | Pcm

type table =
  | Wave_table
  | Bank_a
  | Bank_b
  | Rhythm_bank
  | Rhythm_keys
  | Reserve
  | Pan
  | Programs
  | Rhythm_max
  | Patch_max
  | System_max
  | Timbre_max

type error =
  | Unknown of { rom : rom; sha1 : string }
  | Models_differ of { control : model; pcm : model }
  | Size of { rom : rom; length : int; expected : int }
  | Table_outside of table
  | Wave_outside of int
  | Timbre_outside of { bank : table; index : int }
  | Program_outside of { part : int; program : int }
  | Patch_maximum of { cell : int; value : int }

let model_name = function Mt32 -> "MT-32" | Cm32l -> "CM-32L"
let rom_name = function Control -> "control ROM" | Pcm -> "PCM ROM"

let table_name = function
  | Wave_table -> "PCM wave table"
  | Bank_a -> "timbre bank A"
  | Bank_b -> "timbre bank B"
  | Rhythm_bank -> "rhythm timbre bank"
  | Rhythm_keys -> "rhythm key setup"
  | Reserve -> "partial reserve"
  | Pan -> "pan defaults"
  | Programs -> "program defaults"
  | Rhythm_max -> "rhythm maxima"
  | Patch_max -> "patch maxima"
  | System_max -> "system maxima"
  | Timbre_max -> "timbre maxima"

let error_message = function
  | Unknown { rom; sha1 } -> Printf.sprintf "unknown %s (SHA-1 %s)" (rom_name rom) sha1
  | Models_differ { control; pcm } ->
    Printf.sprintf "the control ROM is an %s's but the PCM ROM is an %s's" (model_name control) (model_name pcm)
  | Size { rom = Control; length; expected } ->
    Printf.sprintf "control ROM of %d bytes; at least %d expected" length expected
  | Size { rom = Pcm; length; expected } -> Printf.sprintf "PCM ROM of %d bytes; %d expected" length expected
  | Table_outside table -> Printf.sprintf "the %s lies outside the control ROM" (table_name table)
  | Wave_outside i -> Printf.sprintf "PCM wave %d lies outside the PCM ROM" i
  | Timbre_outside { bank; index } -> Printf.sprintf "timbre %d of the %s lies outside the control ROM" index (table_name bank)
  | Program_outside { part; program } -> Printf.sprintf "part %d starts on program %d; 0-127 expected" (part + 1) program
  | Patch_maximum { cell; value } -> Printf.sprintf "patch maximum %d in cell %d lets a patch name no timbre" value cell

type wave = { address : int; length : int; looped : bool; pitch : int; tune_fixed : bool }

type t = {
  name : string;
  model : model;
  pcm : string;
  waves : wave array;
  timbres : string;
  rhythm_timbres : rhythm_count;
  rhythm_setup : string;
  reserve : string;
  pan : string;
  programs : string;
  rhythm_max : string;
  patch_max : string;
  system_max : string;
  timbre_max : string;
}

let control_window = 0x10000 (* Synth.h:75 CONTROL_ROM_SIZE *)

(* PCM ROM sizes in bytes (Synth.cpp:797): 256 K words, or 512 K words
   for the 256-wave ROMs *)
let pcm_small = 0x80000
let pcm_large = 0x100000
let large_pcm_count = 256

(* PCM wave table (Synth.cpp:681-689) *)
let wave_entry = 4
let wave_unit = 0x800 (* words: position step and shortest length *)
let wave_length_bits = 0x70
let wave_length_shift = 4
let wave_loop_bit = 0x80
let wave_tune_bit = 0x01

(* Timbres (Structures.h:46-104, 153-156) *)
let common_size = 14
let partial_size = 58
let partials = 4
let timbre_size = common_size + (partials * partial_size)
let padded_timbre = 256
let timbre_count = 256
let bank_size = 64
let bank_b_first = 64
let rhythm_first = 192
let mute_byte = 12
let thirty = 30

let rhythm_keys = 85
let key_size = 4
let parts = 8
let reserve_size = parts + 1
let pan_size = parts + 1
let rhythm_max_size = key_size
let patch_max_size = 16
let system_max_size = 23
let timbre_max_size = common_size + partial_size
let programs_max = 127

(* A patch names timbre group * 64 + number; these keep it on one of
   the 256 timbres. *)
let group_max = 3
let number_max = bank_size - 1

exception Bad of error

let byte s at = Char.code s.[at]
let word_le s at = byte s at lor (byte s (at + 1) lsl 8)

(* [size] bytes from [at] lie in the first 64 KB; no sum here can
   overflow, whatever a known table holds. *)
let inside ~at ~size = at >= 0 && size >= 0 && at <= control_window - size

let table control table ~at ~size =
  if not (inside ~at ~size) then raise (Bad (Table_outside table));
  String.sub control at size

(* Synth.cpp:654-670 reads the 16 bits of a word in the order
   0 9 1 2 3 4 5 6 7 10 11 12 13 14 15 8, counting from bit 7 of the
   first byte [s] down to bit 0 of the second byte [c]. *)
let word s c =
  ((s land 0x80) lsl 8)
  lor ((c land 0x40) lsl 8)
  lor ((s land 0x7F) lsl 7)
  lor ((c land 0x3F) lsl 1)
  lor ((c land 0x80) lsr 7)

let unshuffle pcm =
  let words = String.length pcm / 2 in
  let b = Bytes.create (2 * words) in
  for i = 0 to words - 1 do
    Bytes.set_uint16_le b (2 * i) (word (byte pcm (2 * i)) (byte pcm ((2 * i) + 1)))
  done;
  Bytes.unsafe_to_string b

let waves control map ~words =
  if map.pcm_count < 0 || map.pcm_count > control_window / wave_entry then raise (Bad (Table_outside Wave_table));
  let entries = table control Wave_table ~at:map.pcm_table ~size:(map.pcm_count * wave_entry) in
  Array.init map.pcm_count (fun i ->
      let e = i * wave_entry in
      let address = byte entries e * wave_unit in
      let flags = byte entries (e + 1) in
      let length = wave_unit lsl ((flags land wave_length_bits) lsr wave_length_shift) in
      if address + length > words then raise (Bad (Wave_outside i));
      {
        address;
        length;
        looped = flags land wave_loop_bit <> 0;
        pitch = word_le entries (e + 2);
        tune_fixed = flags land wave_tune_bit <> 0;
      })

let padded_max timbre_max =
  let b = Bytes.make padded_timbre '\000' in
  Bytes.blit_string timbre_max 0 b 0 common_size;
  for p = 0 to partials - 1 do
    Bytes.blit_string timbre_max common_size b (common_size + (p * partial_size)) partial_size
  done;
  Bytes.unsafe_to_string b

(* Copy [len] ROM bytes from [from] into timbre [slot] at [into], each
   lowered to its maximum: Munt lowers ROM timbres as it copies them
   (Synth.cpp:706, 716, 742). *)
let take out ~max ~slot ~fail control ~into ~from ~len =
  if not (inside ~at:from ~size:len) then raise (Bad fail);
  for i = 0 to len - 1 do
    let v = min (byte control (from + i)) (byte max (into + i)) in
    Bytes.set out ((slot * padded_timbre) + into + i) (Char.chr v)
  done

let rec popcount n = if n = 0 then 0 else (n land 1) + popcount (n lsr 1)

(* A compressed timbre (Synth.cpp:696-700) stores the common bytes,
   partial 0, then each later partial whose bit in the mute byte is set.
   A partial not stored repeats the one before it, so partial [p] is
   stored partial number (bits 1..p of the mute byte that are set). The
   mute byte is read as lowered to its maximum. *)
let compressed out ~max ~slot ~fail control ~at =
  let take = take out ~max ~slot ~fail control in
  take ~into:0 ~from:at ~len:common_size;
  let mute = Char.code (Bytes.get out ((slot * padded_timbre) + mute_byte)) in
  for p = 0 to partials - 1 do
    let stored = popcount (mute land ((1 lsl (p + 1)) - 2)) in
    take
      ~into:(common_size + (p * partial_size))
      ~from:(at + common_size + (stored * partial_size))
      ~len:partial_size
  done

let bank out ~max control (b : bank) name ~first ~count =
  let addresses = table control name ~at:b.at ~size:(2 * count) in
  for i = 0 to count - 1 do
    let at = word_le addresses (2 * i) + b.offset in
    let slot = first + i and fail = Timbre_outside { bank = name; index = i } in
    if b.compressed then compressed out ~max ~slot ~fail control ~at
    else take out ~max ~slot ~fail control ~into:0 ~from:at ~len:timbre_size
  done

(* Synth.cpp:822-860 *)
let timbres control map ~max =
  let out = Bytes.make (timbre_count * padded_timbre) '\000' in
  bank out ~max control map.bank_a Bank_a ~first:0 ~count:bank_size;
  bank out ~max control map.bank_b Bank_b ~first:bank_b_first ~count:bank_size;
  let rhythm = { at = map.rhythm_bank; offset = 0; compressed = true } in
  (match map.rhythm_timbres with
   | Sixty_four -> bank out ~max control rhythm Rhythm_bank ~first:rhythm_first ~count:bank_size
   | Thirty ->
     bank out ~max control rhythm Rhythm_bank ~first:rhythm_first ~count:thirty;
     Bytes.blit out (rhythm_first * padded_timbre) out
       ((rhythm_first + thirty) * padded_timbre)
       (thirty * padded_timbre)
     (* 252-255 stay zero *));
  Bytes.unsafe_to_string out

let find digest list = List.assoc_opt digest list

let load ~known ~control ~pcm =
  let control_sha1 = Midi_sha1.digest control in
  let pcm_sha1 = Midi_sha1.digest pcm in
  match (find control_sha1 known.controls, find pcm_sha1 known.pcms) with
  | None, _ -> Error (Unknown { rom = Control; sha1 = control_sha1 })
  | _, None -> Error (Unknown { rom = Pcm; sha1 = pcm_sha1 })
  | Some c, Some pcm_model when c.model <> pcm_model -> Error (Models_differ { control = c.model; pcm = pcm_model })
  | Some c, Some _ -> (
    let map = c.map in
    let pcm_bytes = if map.pcm_count = large_pcm_count then pcm_large else pcm_small in
    if String.length control < control_window then
      Error (Size { rom = Control; length = String.length control; expected = control_window })
    else if String.length pcm <> pcm_bytes then
      Error (Size { rom = Pcm; length = String.length pcm; expected = pcm_bytes })
    else
      try
        let get = table control in
        let timbre_max = padded_max (get Timbre_max ~at:map.timbre_max ~size:timbre_max_size) in
        let programs = get Programs ~at:map.programs ~size:parts in
        String.iteri
          (fun part c ->
            if Char.code c > programs_max then raise (Bad (Program_outside { part; program = Char.code c })))
          programs;
        let patch_max = get Patch_max ~at:map.patch_max ~size:patch_max_size in
        List.iter
          (fun (cell, limit) ->
            let value = byte patch_max cell in
            if value > limit then raise (Bad (Patch_maximum { cell; value })))
          [ (0, group_max); (1, number_max) ];
        Ok
          {
            name = c.name;
            model = c.model;
            pcm = unshuffle pcm;
            waves = waves control map ~words:(pcm_bytes / 2);
            timbres = timbres control map ~max:timbre_max;
            rhythm_timbres = map.rhythm_timbres;
            rhythm_setup = get Rhythm_keys ~at:map.rhythm_keys ~size:(rhythm_keys * key_size);
            reserve = get Reserve ~at:map.reserve ~size:reserve_size;
            pan = get Pan ~at:map.pan ~size:pan_size;
            programs;
            rhythm_max = get Rhythm_max ~at:map.rhythm_max ~size:rhythm_max_size;
            patch_max;
            system_max = get System_max ~at:map.system_max ~size:system_max_size;
            timbre_max;
          }
      with Bad e -> Error e)

let name t = t.name
let model t = t.model
let pcm_words t = String.length t.pcm / 2
let pcm_word t i = String.get_uint16_le t.pcm (2 * i)
let waves t = Array.length t.waves
let wave t i = t.waves.(i)
let timbres t = t.timbres
let rhythm_timbres t = t.rhythm_timbres
let rhythm_setup t = t.rhythm_setup
let reserve t = t.reserve
let pan t = t.pan
let programs t = t.programs
let rhythm_max t = t.rhythm_max
let patch_max t = t.patch_max
let system_max t = t.system_max
let timbre_max t = t.timbre_max
