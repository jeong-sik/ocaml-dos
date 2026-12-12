(* The TVA of one partial. See midi_mt32_tva.mli. Behaviour from Munt
   TVA.cpp:72-385, the path of the later control ROMs (no quirks). *)

module T = Midi_mt32_tables
module R = Midi_mt32_ramp
module N = Midi_mt32_note
module P = Midi_mt32_timbre

(* Phases: the basic level, the four envelope points, held, falling,
   ended. Going from phase [p] uses the times and levels at index [p]. *)
let basic = 0
let attack = 1
let second = 2
let third = 3
let fourth = 4
let held = 5
let falling = 6
let ended = 7

let amp_max = 155
let down = 0x80
let fastest = 127

(* A ramp started the wrong way round reaches its target on its first
   sample: the device jumps this way. *)
let jump_to ~target ~from = if target >= from then down lor fastest else fastest

(* The attenuation of a level with the ramp's fraction bits: 65544 less
   the level in 1/4096 octave (Munt Partial.cpp:271-276) *)
let silent = 65544
let amp_shift = R.fraction_bits - 8

let bias_max = 255
let bias_shift = 5
let velocity_middle = 64
let sens_middle = 50
let velocity_shift = 6
let resonance_shift = 1

type t = {
  ramp : R.t;
  mutable phase : int;
  mutable target : int;
  mutable playing : bool;
  mutable bias : int;
  mutable velocity_cut : int;
  mutable key_time : int;
}

let create () =
  { ramp = R.create (); phase = ended; target = 0; playing = false; bias = 0; velocity_cut = 0; key_time = 0 }

let playing t = t.playing

let start t ~target ~increment phase =
  t.target <- target;
  t.phase <- phase;
  R.start t.ramp ~target ~increment

let finish t phase =
  t.phase <- phase;
  t.playing <- false

let bias_cut ~point ~level key = (N.bias_distance ~point key * T.bias_amp level) asr bias_shift

(* The velocity's cut: |s - 50| less (s - 50)(v - 64)/64, rounded down;
   never below 0 *)
let velocity_cut ~sens velocity =
  let d = sens - sens_middle in
  abs d - ((d * (velocity - velocity_middle)) asr velocity_shift)

(* Every cut is 0 or more, so the device's stop at 0 after each is the
   same as one at the end. *)
let basic_amp t (n : N.t) =
  let p = n.partial in
  let from_part =
    if n.ring_slave then 0
    else
      T.master_cut n.system.master_volume
      + T.level_cut n.part.volume
      + T.level_cut n.part.expression
      + match n.rhythm_level with None -> 0 | Some l -> T.level_cut l
  in
  let cuts = from_part + t.bias + T.level_cut p.tva.level + t.velocity_cut + (p.tvf.resonance asr resonance_shift) in
  max 0 (amp_max - cuts)

let reset t (n : N.t) =
  let v = n.partial.tva in
  t.playing <- true;
  t.key_time <- N.key_time ~keyfollow:v.tva_time_keyfollow n.key;
  t.bias <-
    min bias_max
      (min bias_max (bias_cut ~point:v.bias_point1 ~level:v.bias_level1 n.key)
      + min bias_max (bias_cut ~point:v.bias_point2 ~level:v.bias_level2 n.key));
  t.velocity_cut <- velocity_cut ~sens:v.tva_velocity n.velocity;
  let amp = basic_amp t n in
  (* with T1 0 the first point is jumped to at once *)
  let target, phase = if v.tva_times.(0) = 0 then (amp + v.tva_levels.(0), attack) else (amp, basic) in
  R.reset t.ramp;
  t.target <- 0;
  start t ~target ~increment:(down lor fastest) phase

(* A fall of time [time] 1-100 runs down at speed 128 - time; time 0 at
   once (an increment of 1 upwards towards a lower target) *)
let fall time = if time = 0 then 1 else down lor (down - time)

(* From the levels of phase [phase] on, does every one stay 0? *)
let silent_from (l : int array) phase =
  l.(3) = 0
  && (phase = fourth || (l.(2) = 0 && (phase = third || (l.(1) = 0 && (phase = second || (l.(0) = 0 && phase = attack))))))

(* The speed to [target] in time [time] from the present target. A
   target equal to it is moved one level down; 0 becomes 1, which the
   device reaches as a fall of 255 levels (Munt TVA.cpp:342-356). *)
let towards t ~target ~time =
  let delta = target - t.target in
  let target, distance, up =
    if delta > 0 then (target, delta, true)
    else if delta < 0 then (target, -delta, false)
    else if target > 0 then (target - 1, 1, false)
    else (1, 0xFF, false)
  in
  let speed = max 1 (T.time_log distance - time) in
  (target, if up then speed else down lor speed)

let next_phase t (n : N.t) =
  let v = n.partial.tva in
  if t.phase < ended && t.playing then begin
    let phase = t.phase + 1 in
    if phase = ended then finish t phase
    else
      let quiet = silent_from v.tva_levels phase in
      let index = t.phase in
      if (not quiet) && (phase = held || phase = falling) then begin
        if v.tva_levels.(3) = 0 then finish t phase
        else if not n.sustains then start t ~target:0 ~increment:(fall v.tva_times.(4)) falling
        else start t ~target:(basic_amp t n + v.tva_levels.(3)) ~increment:0 phase
      end
      else begin
        let target = if quiet then 0 else basic_amp t n + v.tva_levels.(index) in
        let time =
          if phase = attack then begin
            let time = v.tva_times.(index) - ((n.velocity - velocity_middle) asr (velocity_shift - v.time_velocity)) in
            if time <= 0 && v.tva_times.(index) <> 0 then 1 else time
          end
          else v.tva_times.(index) - t.key_time
        in
        if time > 0 then
          let target, increment = towards t ~target ~time in
          start t ~target ~increment phase
        else start t ~target ~increment:(jump_to ~target ~from:t.target) phase
      end
  end

let next t n =
  let value = R.next t.ramp in
  if R.interrupt t.ramp then next_phase t n;
  ((silent lsl amp_shift) - value) asr amp_shift

(* time_log less this for a held level that follows the volume *)
let follow_speed = 2

let recalc_sustain t (n : N.t) =
  let v = n.partial.tva in
  if t.phase = held && v.tva_levels.(3) <> 0 then begin
    let target = basic_amp t n + v.tva_levels.(3) in
    let delta = target - t.target in
    let speed = T.time_log (abs delta) - follow_speed in
    start t ~target ~increment:(if delta >= 0 then speed else down lor speed) fourth
  end

let start_decay t (n : N.t) =
  if t.phase < falling then start t ~target:0 ~increment:(fall n.partial.tva.tva_times.(4)) falling

let start_abort t = start t ~target:64 ~increment:(down lor fastest) falling
