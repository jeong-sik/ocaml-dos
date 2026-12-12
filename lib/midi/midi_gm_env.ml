(* Envelopes and LFOs of a SoundFont 2 voice. See midi_gm_env.mli. *)

let q16 = Midi_tables.q16
let q30 = Midi_tables.q30

type phase = Delay | Attack | Hold | Decay | Sustain | Release | Finished

module Vol = struct
  (* Attenuation is counted in 1/65536 cB so a 100 s decay still moves
     every sample. *)
  let unit_bits = 16
  let full_change = 1000 lsl unit_bits   (* 100 dB, "100%" of 8.1.2 *)
  let silence = 960 lsl unit_bits        (* 96 dB, 9.1.7 *)
  let to_q8 a = a asr (unit_bits - Midi_tables.frac_bits)

  type t = {
    mutable phase : phase;
    mutable pos : int;
    mutable delay : int;
    mutable attack : int;
    mutable hold : int;
    mutable decay_rate : int;
    mutable sustain : int;
    mutable release_rate : int;
    mutable atten : int;
  }

  let create () =
    { phase = Finished; pos = 0; delay = 0; attack = 0; hold = 0; decay_rate = 1; sustain = 0;
      release_rate = 1; atten = silence }

  let rate_of samples = max 1 (full_change / max 1 samples)

  let start t ~delay ~attack ~hold ~decay ~sustain_cb ~release =
    t.phase <- Delay;
    t.pos <- 0;
    t.delay <- delay;
    t.attack <- attack;
    t.hold <- hold;
    t.decay_rate <- rate_of decay;
    t.sustain <- sustain_cb lsl unit_bits;
    t.release_rate <- rate_of release;
    t.atten <- 0

  let gain_q30 t =
    match t.phase with
    | Delay | Finished -> 0
    | Attack -> q30 * t.pos / max 1 t.attack
    | Hold -> q30
    | Decay | Sustain | Release -> Midi_tables.gain_q30 ~cb_q8:(to_q8 t.atten)

  let enter t phase =
    t.phase <- phase;
    t.pos <- 0;
    match phase with Decay -> t.atten <- 0 | Delay | Attack | Hold | Sustain | Release | Finished -> ()

  (* A phase of zero length is crossed even when no sample is left. *)
  let rec advance t r =
    match t.phase with
    | Delay -> timed t r t.delay Attack
    | Attack -> timed t r t.attack Hold
    | Hold -> timed t r t.hold Decay
    | Decay ->
      let k = min r ((t.sustain - t.atten + t.decay_rate - 1) / t.decay_rate) in
      t.atten <- t.atten + (max 0 k * t.decay_rate);
      if t.atten >= t.sustain then begin
        t.atten <- t.sustain;
        enter t (if t.atten >= silence then Finished else Sustain)
      end
    | Sustain | Finished -> ()
    | Release ->
      t.atten <- t.atten + (r * t.release_rate);
      if t.atten >= silence then enter t Finished

  and timed t r len next =
    let k = min r (len - t.pos) in
    t.pos <- t.pos + k;
    if t.pos >= len then begin
      enter t next;
      advance t (r - k)
    end

  let release t =
    match t.phase with
    | Delay | Finished -> enter t Finished
    | Attack ->
      t.atten <- Midi_tables.cb_q8_of_gain (gain_q30 t) lsl (unit_bits - Midi_tables.frac_bits);
      enter t Release
    | Hold ->
      t.atten <- 0;
      enter t Release
    | Decay | Sustain -> enter t Release
    | Release -> ()

  let set_release t samples = t.release_rate <- rate_of samples
  let finished t = t.phase = Finished
  let releasing t = match t.phase with Release | Finished -> true | Delay | Attack | Hold | Decay | Sustain -> false
end

module Mod = struct
  (* The level is Q30 inside so slow ramps still move. *)
  let to_q16 l = l asr 14

  type t = {
    mutable phase : phase;
    mutable pos : int;
    mutable delay : int;
    mutable attack : int;
    mutable hold : int;
    mutable decay_rate : int;
    mutable sustain : int;
    mutable release_rate : int;
    mutable level : int;
  }

  let create () =
    { phase = Finished; pos = 0; delay = 0; attack = 0; hold = 0; decay_rate = 1; sustain = 0;
      release_rate = 1; level = 0 }

  let rate_of samples = max 1 (q30 / max 1 samples)

  let start t ~delay ~attack ~hold ~decay ~sustain_q16 ~release =
    t.phase <- Delay;
    t.pos <- 0;
    t.delay <- delay;
    t.attack <- attack;
    t.hold <- hold;
    t.decay_rate <- rate_of decay;
    t.sustain <- sustain_q16 lsl 14;
    t.release_rate <- rate_of release;
    t.level <- 0

  let current t =
    match t.phase with
    | Delay | Finished -> 0
    | Attack -> q30 * t.pos / max 1 t.attack
    | Hold -> q30
    | Decay | Sustain | Release -> t.level

  let enter t phase =
    t.phase <- phase;
    t.pos <- 0;
    match phase with Decay -> t.level <- q30 | Delay | Attack | Hold | Sustain | Release | Finished -> ()

  let rec advance t r =
    match t.phase with
    | Delay -> timed t r t.delay Attack
    | Attack -> timed t r t.attack Hold
    | Hold -> timed t r t.hold Decay
    | Decay ->
      let k = min r ((t.level - t.sustain + t.decay_rate - 1) / t.decay_rate) in
      t.level <- t.level - (max 0 k * t.decay_rate);
      if t.level <= t.sustain then begin
        t.level <- t.sustain;
        enter t Sustain
      end
    | Sustain | Finished -> ()
    | Release ->
      t.level <- t.level - (r * t.release_rate);
      if t.level <= 0 then begin
        t.level <- 0;
        enter t Finished
      end

  and timed t r len next =
    let k = min r (len - t.pos) in
    t.pos <- t.pos + k;
    if t.pos >= len then begin
      enter t next;
      advance t (r - k)
    end

  let release t =
    match t.phase with
    | Delay | Finished -> enter t Finished
    | Attack | Hold | Decay | Sustain ->
      t.level <- current t;
      enter t Release
    | Release -> ()

  let level_q16 t = to_q16 (current t)
end

module Lfo = struct
  type t = { mutable delay : int; mutable phase : int; mutable step : int }

  let create () = { delay = 0; phase = 0; step = 0 }

  let start t ~delay ~step_q32 =
    t.delay <- delay;
    t.phase <- 0;
    t.step <- step_q32

  let turn_mask = (1 lsl 32) - 1

  let advance t n =
    if t.delay >= n then t.delay <- t.delay - n
    else begin
      let run = n - t.delay in
      t.delay <- 0;
      t.phase <- (t.phase + (run * t.step)) land turn_mask
    end

  (* the top two bits pick the quarter; the next 16 are the place in it *)
  let value_q16 t =
    if t.delay > 0 then 0
    else
      let f = (t.phase lsr 14) land (q16 - 1) in
      match t.phase lsr 30 with
      | 0 -> f
      | 1 -> q16 - f
      | 2 -> -f
      | _ (* 3: the phase is 32 bits *) -> f - q16
end

(* MIDI key 0, 440 x 2^(-69/12) = 8.1757989 Hz, in Q16 *)
let key0_hz_q16 = 535810

(* A ratio of 2^40 or more would overflow beside the Q16 frequency; above
   it eight bits of the ratio are let go, and past 2^48 even that would. *)
let wide_ratio = 1 lsl 40
let widest_ratio = 1 lsl 48

let turns_q32 ~rate ~cents_q8 =
  let r = Midi_tables.ratio_q32 ~cents_q8 in
  if r < wide_ratio then ((r * key0_hz_q16) asr 16) / rate
  else if r < widest_ratio then (((r asr 8) * key0_hz_q16) asr 8) / rate
  else invalid_arg "Midi_gm_env.turns_q32: past 16 octaves above key 0"

