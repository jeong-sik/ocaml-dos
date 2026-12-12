(* What the envelopes of one partial read. See midi_mt32_note.mli. *)

type system = Midi_mt32_settings.system = { mutable master_volume : int; mutable master_tune : int }

type part = Midi_mt32_settings.controls = {
  mutable volume : int;
  mutable expression : int;
  mutable modulation : int;
  mutable bend : int;
}

type t = {
  key : int;
  velocity : int;
  sustains : bool;
  partial : Midi_mt32_timbre.partial;
  pcm : Midi_mt32_rom.wave option;
  rhythm_level : int option;
  ring_slave : bool;
  fine_tune : int;
  part : part;
  system : system;
}

let middle_key = 60
let key_time_bits = 5
let key_time ~keyfollow key = if keyfollow = 0 then 0 else (key - middle_key) asr (key_time_bits - keyfollow)

(* Munt TVA.cpp:72-86, TVF.cpp:70-86 *)
let above_bit = 0x40
let point_mask = above_bit - 1
let lowest_point_key = 33

let bias_distance ~point key =
  let at = (point land point_mask) + lowest_point_key in
  max 0 (if point land above_bit = 0 then at - key else key - at)
