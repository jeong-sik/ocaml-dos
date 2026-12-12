(* The TVF of one partial. See midi_mt32_tvf.mli. Behaviour from Munt
   TVF.cpp:58-245, the path of the later control ROMs (no quirks). *)

module T = Midi_mt32_tables
module R = Midi_mt32_ramp
module N = Midi_mt32_note

(* Phases as the TVA's: going from phase [p] uses the times and levels
   at index [p]. The envelope starts towards L1 in phase 1. *)
let first = 1
let held = 5
let falling = 6
let ended = 7

let down = 0x80
let fastest = 127
let jump_to ~target ~from = if target >= from then down lor fastest else fastest
let fall time = if time = 0 then 1 else down lor (down - time)

(* The base cutoff, in 1/16 of a level until the end (Munt TVF.cpp:58-111) *)
let per_cutoff = 16
let cutoff_offset = 800
let pitch_room = 3584 (* a cutoff of 0 or more keeps cutoff + pitch / 16 at this or under *)
let pitch_shift = 4
let lowest = -2048
let rounding = 2056 (* level 128 (2048) and half a level's rounding (8) *)
let level_max = 255

let base_of (n : N.t) ~base_pitch =
  let p = n.partial in
  let c = (T.cutoff_keyfollow p.tvf.keyfollow - T.cutoff_keyfollow p.wg.pitch_keyfollow) * (n.key - N.middle_key) in
  let c = c - (N.bias_distance ~point:p.tvf.bias_point n.key * T.bias_cutoff p.tvf.bias_level) in
  let c = c + ((p.tvf.cutoff * per_cutoff) - cutoff_offset) in
  let c = if c >= 0 then c - max 0 ((base_pitch asr pitch_shift) + c - pitch_room) else max lowest c in
  min level_max ((c + rounding) asr pitch_shift)

(* The envelope's depth for a note:
   (v x s / 64 + 109 - s + (key - 60) / 2^(4 - k)) x depth / 64 *)
let depth_base = 109
let depth_shift = 6
let key_shift = 4

let level_mult (n : N.t) =
  let f = n.partial.tvf in
  let m =
    ((n.velocity * f.env_velocity) asr depth_shift)
    + depth_base - f.env_velocity
    + ((n.key - N.middle_key) asr (key_shift - f.depth_keyfollow))
  in
  min level_max ((max 0 m * f.env_depth) asr depth_shift)

let level_shift = 8
let cutoff_max = Midi_mt32_wave.cutoff_max lsl R.fraction_bits

type t = {
  ramp : R.t;
  mutable phase : int;
  mutable target : int;
  mutable base : int;
  mutable mult : int;
  mutable key_time : int;
}

let create () = { ramp = R.create (); phase = ended; target = 0; base = 0; mult = 0; key_time = 0 }
let base_cutoff t = t.base

let start t ~target ~increment phase =
  t.target <- target;
  t.phase <- phase;
  R.start t.ramp ~target ~increment

let level t l = (t.mult * l) asr level_shift

let reset t (n : N.t) ~base_pitch =
  let f = n.partial.tvf in
  t.base <- base_of n ~base_pitch;
  t.mult <- level_mult n;
  t.key_time <- N.key_time ~keyfollow:f.time_keyfollow n.key;
  let target = level t f.tvf_levels.(0) in
  let time = f.tvf_times.(0) - t.key_time in
  let increment = if time <= 0 then down lor fastest else max 1 (T.time_log target - time) in
  R.reset t.ramp;
  t.target <- 0;
  start t ~target ~increment first

let start_decay t (n : N.t) =
  if t.phase < falling then start t ~target:0 ~increment:(fall n.partial.tvf.tvf_times.(4)) falling

(* A target equal to the present one is moved a level away: down, or up
   from 0 (Munt TVF.cpp:220-236) *)
let towards t ~target ~time =
  let delta = target - t.target in
  let target, delta =
    if delta <> 0 then (target, delta) else if target = 0 then (1, 1) else (target - 1, -1)
  in
  let speed = max 1 (T.time_log (abs delta) - time) in
  (target, if delta < 0 then down lor speed else speed)

let next_phase t (n : N.t) =
  let f = n.partial.tvf in
  let phase = t.phase + 1 in
  if phase = ended then start t ~target:0 ~increment:0 phase
  else if phase = held || phase = falling then begin
    if n.sustains then start t ~target:(level t f.tvf_levels.(3)) ~increment:0 phase
    else begin
      (* the device falls from L4 only when it reaches the held phase;
         from the falling phase it stays (Munt TVF.cpp:203-210) *)
      t.phase <- phase;
      if phase < falling then start t ~target:0 ~increment:(fall f.tvf_times.(4)) falling
    end
  end
  else
    let index = t.phase in
    let target = level t f.tvf_levels.(index) in
    let time = f.tvf_times.(index) - t.key_time in
    if time > 0 then
      let target, increment = towards t ~target ~time in
      start t ~target ~increment phase
    else start t ~target ~increment:(jump_to ~target ~from:t.target) phase

let next t n =
  let value = R.next t.ramp in
  if R.interrupt t.ramp then next_phase t n;
  min cutoff_max ((t.base lsl R.fraction_bits) + value)
