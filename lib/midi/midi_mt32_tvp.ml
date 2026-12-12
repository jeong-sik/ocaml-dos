(* The TVP of one partial. See midi_mt32_tvp.mli. Behaviour from Munt
   TVP.cpp:100-374, the path of the later control ROMs (no quirks). *)

module T = Midi_mt32_tables
module N = Midi_mt32_note

let pitch_max = Midi_mt32_wave.pitch_max

(* Base pitch (Munt TVP.cpp:100-135) *)
let keyfollow_shift = 13
let coarse_middle = 36
let semitones = 12
let fine_middle = 50
let cents = 1200
let saw_pitch = 33037 (* a sawtooth sounds an octave up: a lower base (Munt TVP.cpp:120) *)

let base_pitch (n : N.t) =
  let w = n.partial.wg in
  let wave =
    match n.pcm with
    | Some wave -> wave.pitch
    | None -> if w.waveform land 1 = 0 then Midi_mt32_wave.square_pitch else saw_pitch
  in
  let p =
    ((T.key_pitch n.key * T.pitch_keyfollow w.pitch_keyfollow) asr keyfollow_shift)
    + ((w.coarse - coarse_middle) * T.octave / semitones)
    + ((w.fine - fine_middle) * T.octave / cents)
    + ((n.fine_tune - fine_middle) * T.octave / cents)
    + wave
  in
  max 0 (min pitch_max p)

(* The envelope's offset for a level: (l - 50) x velocity factor /
   2^(16 - depth). The factor is 21845 (64 semitones) less the
   velocity's share, for a sensitivity 1-3 (Munt TVP.cpp:137-161). *)
let full_factor = 21845
let factor_shift = 15
let velocity_max = 127
let reversed_shift = 5
let level_shift = 16

let velocity_factor ~sens velocity =
  if sens = 0 then full_factor
  else
    let scaled = (velocity_max - velocity) lsl (reversed_shift + sens) in
    (((1 lsl factor_shift) - scaled) * full_factor) asr factor_shift

let offset (n : N.t) level =
  let e = n.partial.pitch_env in
  ((level - fine_middle) * velocity_factor ~sens:e.velocity n.velocity) asr (level_shift - e.depth)

(* The timer *)
let samples_per_update = 8
let ticks_per_update = 125
let big_tick_bits = 8
let duration_max = 32767
let span_bits = 12
let delta_max = 32767

(* The device keeps a line's change per big tick in 15 bits: the size
   of the change shifted left until its top bit is bit 15, times 2^14,
   over the divisor, with a right shift that undoes the scaling. A point
   on the line is the target less the big ticks still to go times that
   change. When the shift passes 13 the big ticks to go lose their low
   bits first, so the line moves in steps and can start a few units from
   the present offset (Munt TVP.cpp:282-319, 352-370). *)
let top_bit = 15
let rate_bits = 14
let shift_extra = 2
let ticks_shift_max = 13

(* the left shift that brings the top bit of [size] (1-32767) to bit 15 *)
let leading_shift size =
  let rec go n = if size lsl n >= 1 lsl top_bit then n else go (n + 1) in
  go 0

(* Phases: 0 start, 1-3 towards L1-L3, then the LFO in phase 3; 5 the
   note-off, 6 towards L4 and held *)
let lfo_phase = 3
let decay_phase = 5
let last_phase = 6
let lfo_shift = 7
let lfo_rate_top = 101

type t = {
  mutable phase : int;
  mutable base : int;
  mutable current : int; (* the envelope's offset *)
  mutable target : int; (* without the LFO *)
  mutable lfo : int;
  mutable key_time : int;
  mutable time : int; (* timer ticks *)
  mutable countdown : int; (* samples to the next update *)
  (* the line under way: to [towards] at big tick [until], changing by
     [rate] / 2^[shift] a big tick *)
  mutable towards : int;
  mutable until : int;
  mutable rate : int;
  mutable shift : int;
  mutable pitch : int;
}

let create () =
  {
    phase = 0;
    base = 0;
    current = 0;
    target = 0;
    lfo = 0;
    key_time = 0;
    time = 0;
    countdown = 0;
    towards = 0;
    until = 0;
    rate = 0;
    shift = 0;
    pitch = 0;
  }

let pitch t = t.pitch
let big_tick t = t.time asr big_tick_bits

let reset t (n : N.t) =
  let e = n.partial.pitch_env in
  t.phase <- 0;
  t.base <- base_pitch n;
  t.current <- offset n e.levels.(0);
  t.target <- t.current;
  t.lfo <- 0;
  t.key_time <- N.key_time ~keyfollow:e.time_keyfollow n.key;
  t.time <- 0;
  t.countdown <- 0;
  t.towards <- t.current;
  t.until <- 0;
  t.rate <- 0;
  t.shift <- 0;
  t.pitch <- t.base

let update t (n : N.t) =
  let tune =
    match n.pcm with
    | Some w when w.tune_fixed -> 0
    | Some _ | None -> n.system.master_tune
  in
  let bend = if n.partial.wg.bender then n.part.bend else 0 in
  t.pitch <- max 0 (min pitch_max (t.base + t.current + tune + bend))

(* A line from the present offset to [towards] over duration [d]: the
   divisor of (d - 1) mod 8 x 2^((d - 1) / 8) / 4096 big ticks, at most
   32767. A change wider than 32767 is cut to it, as the device's 16-bit
   delta is. *)
let glide t ~towards d =
  let d = d - 1 in
  let divisor = T.pitch_divisor (d land 7) and upper = d lsr 3 in
  let delta = max (-delta_max) (min delta_max (towards - t.current)) in
  let size = abs delta in
  let left = if size = 0 then 0 else leading_shift size in
  let rate = (size lsl (rate_bits + left)) / divisor in
  t.towards <- towards;
  t.rate <- (if delta < 0 then -rate else rate);
  t.shift <- left + upper + shift_extra;
  t.until <- big_tick t + min duration_max ((divisor lsl upper) asr span_bits)

let rec reached t (n : N.t) =
  t.current <- t.target + t.lfo;
  if t.phase = lfo_phase then begin
    let l = n.partial.pitch_lfo in
    let swing = (((n.part.modulation * l.modulation) asr lfo_shift) + l.lfo_depth) lsl 1 in
    t.lfo <- (if t.rate > 0 then -swing else swing);
    glide t ~towards:(t.target + t.lfo) (lfo_rate_top - l.rate);
    update t n
  end
  else if t.phase = last_phase then update t n
  else next_phase t n

and next_phase t (n : N.t) =
  let e = n.partial.pitch_env in
  t.phase <- t.phase + 1;
  let index = if t.phase = last_phase then 4 else t.phase in
  t.target <- offset n e.levels.(index);
  let d = e.times.(index - 1) - t.key_time in
  if d > 0 then begin
    glide t ~towards:t.target d;
    update t n
  end
  else reached t n

let process t (n : N.t) =
  if t.phase = 0 then reached t n
  else if t.phase = decay_phase then next_phase t n
  else
    (* big ticks past the end: negative while the line runs *)
    let past = big_tick t - t.until in
    if past >= 0 then reached t n
    else begin
      let past, shift =
        if t.shift > ticks_shift_max then (past asr (t.shift - ticks_shift_max), ticks_shift_max) else (past, t.shift)
      in
      t.current <- t.towards + ((past * t.rate) asr shift);
      update t n
    end

let next t n =
  if t.countdown = 0 then begin
    t.countdown <- samples_per_update;
    process t n;
    t.time <- t.time + ticks_per_update;
    t.countdown <- t.countdown - 1;
    true
  end
  else begin
    t.countdown <- t.countdown - 1;
    false
  end

let start_decay t =
  t.phase <- decay_phase;
  t.lfo <- 0;
  t.until <- big_tick t
