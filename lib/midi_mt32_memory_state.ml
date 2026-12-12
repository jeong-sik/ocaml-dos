(* The MT-32's memory in a snapshot (RFC 0009 「스냅숏」): the profile,
   then every area as it is now. The power-on areas follow from the
   profile. Reading refuses any byte the memory could not hold: above
   the largest of its maximum, its power-on value and what a copy or a
   controller can put there, or a timbre temp byte taken from a ROM
   timbre its part does not name. *)

open Midi_mt32_layout
module Io = Midi_state_io

(* A timbre temp byte taken from its part's ROM timbre is written as
   this, which no cell holds. *)
let rom_cell = 0xFF
let timbre_top = 255
let bank_m_last = bank_m_end - 1

let timbre_temp_string a =
  String.init (Array.length a.timbre_temp) (fun o ->
      let v = a.timbre_temp.(o) in
      Char.chr (if v = from_source then rom_cell else v))

let save (o : Io.sink) t =
  P.save o t.profile;
  Io.put_bool o t.tuned;
  let a = t.now in
  o.put_string (Bytes.to_string a.patch_temp);
  o.put_string (Bytes.to_string a.rhythm_temp);
  Array.iter (o.put_int ~what:"MT-32 timbre temp source" ~lo:no_source ~hi:timbre_top) a.sources;
  o.put_string (timbre_temp_string a);
  o.put_string (Bytes.to_string a.patches);
  o.put_string (Bytes.to_string a.timbres);
  o.put_string (Bytes.to_string a.system)

(* What a program change copies into a patch temp: a power-on patch
   names timbre n / 64, n mod 64 of 128, and the rest is [power_patch] *)
let patch_power_top c = if c = group_cell then (patches - 1) / user_timbres else if c = number_cell then user_timbres - 1 else power_patch.(c)

(* What a controller writes ({!Midi_mt32_memory.set}) *)
let set_top c = if c = bender_range_cell then bender_range_max else if c = level_cell then level_max else if c = pan_cell then pan_max else 0

let top (p : P.t) power kind o =
  let cell s c = Char.code s.[c] in
  match kind with
  | Patch_temp ->
    let c = o mod patch_temp_size in
    List.fold_left max (cell p.patch_max c)
      [ Bytes.get_uint8 power.patch_temp o; (if c < patch_size then patch_power_top c else 0); set_top c ]
  | Patches -> max (cell p.patch_max (o mod patch_size)) (Bytes.get_uint8 power.patches o)
  | Rhythm_temp -> max (cell p.rhythm_max (o mod key_size)) (Bytes.get_uint8 power.rhythm_temp o)
  | System -> max (cell p.system_max o) (Bytes.get_uint8 power.system o)
  | Timbre_temp -> P.timbre_cell_max p (o mod P.timbre_size)
  | Timbres -> P.timbre_cell_max p (o mod P.padded_timbre)

let kind_name = function
  | Patch_temp -> "patch temp"
  | Rhythm_temp -> "rhythm setup"
  | Timbre_temp -> "timbre temp"
  | Patches -> "patch memory"
  | Timbres -> "timbre memory"
  | System -> "system area"

let area (i : Io.source) profile power kind ~length =
  let s = i.get_string () in
  if String.length s <> length then i.fail ("MT-32 " ^ kind_name kind ^ " of another size");
  String.iteri
    (fun o c -> if Char.code c > top profile power kind o then i.fail ("MT-32 " ^ kind_name kind ^ " byte past its maximum"))
    s;
  Bytes.of_string s

let load (i : Io.source) =
  let profile = P.load i in
  let power = power_on profile in
  let tuned = Io.get_bool i in
  let area = area i profile power in
  let patch_temp = area Patch_temp ~length:(Bytes.length power.patch_temp) in
  let rhythm_temp = area Rhythm_temp ~length:(Bytes.length power.rhythm_temp) in
  let sources =
    Array.init parts (fun _ ->
        let s = i.get_int ~what:"MT-32 timbre temp source" ~lo:no_source ~hi:timbre_top in
        if s >= bank_m && s <= bank_m_last then i.fail "an MT-32 timbre temp names bank M, which it copies";
        s)
  in
  let cells = i.get_string () in
  if String.length cells <> Array.length power.timbre_temp then i.fail "MT-32 timbre temp of another size";
  let timbre_temp =
    Array.init (String.length cells) (fun o ->
        let v = Char.code cells.[o] in
        if v = rom_cell then
          if sources.(o / P.timbre_size) = no_source then i.fail "an MT-32 timbre temp byte names no ROM timbre"
          else from_source
        else if v > top profile power Timbre_temp o then i.fail "MT-32 timbre temp byte past its maximum"
        else v)
  in
  let patches = area Patches ~length:(Bytes.length power.patches) in
  let timbres = area Timbres ~length:(Bytes.length power.timbres) in
  let system = area System ~length:(Bytes.length power.system) in
  { now = { patch_temp; rhythm_temp; timbre_temp; sources; patches; timbres; system }; power; profile; tuned }
