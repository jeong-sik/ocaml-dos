(* One LA32 wave generator. See midi_mt32_wave.mli. *)

module T = Midi_mt32_tables

let sample_rate = 32000
let full_bits = 13
let full = 1 lsl full_bits
(* The largest 13-bit size: the ring modulator keeps its sign. Munt's
   exponent table interpolates up to 8189 (LA32WaveGenerator.cpp:40-46). *)
let top = full - 1
let pitch_max = 59392
let square_pitch = 37133
let cutoff_middle = 128
let cutoff_max = 240
let q30 = Midi_tables.q30
let mul a b = (a * b) asr 30

(* Phases are Q32 turns. A period of the square wave is cut, in
   "stretched" units, into four quarter sines of [quarter] each and two
   flat stretches; the stretch factor [k] (Q16) maps a phase to them. *)
let turn = 1 lsl 32
let turn_mask = turn - 1
let quarter = 1 lsl 30
let stretch_bits = 16
(* Midi_tables' sine takes a phase of [Midi_tables.turn] a turn *)
let sine_turn_bits =
  let rec bits n = if n <= 1 then 0 else 1 + bits (n lsr 1) in
  bits Midi_tables.turn

let phase_to_sine = 32 - sine_turn_bits
let half_turn = Midi_tables.turn / 2

(* A pitch in 1/4096 octave as Midi_tables cents: 1200 x 256 / 4096 *)
let cents_q8_per_pitch = 75
let ratio_of_pitch p = Midi_tables.ratio_q32 ~cents_q8:(cents_q8_per_pitch * p)

(* A synthesised wave of pitch [p] steps 2^(p/4096 + 16) Q32 turns a
   sample (32000 x 2^(p/4096 - 16) Hz); a PCM wave 2^(p/4096 - 5)
   samples, kept with [pcm_bits] fraction bits. *)
let synth_octaves = 16
let pcm_bits = 16
let pcm_octaves = 5
let synth_step p = ratio_of_pitch (p - (synth_octaves * T.octave))
let pcm_step p = synth_step p asr (synth_octaves - pcm_bits + pcm_octaves)

(* Cutoff. Levels arrive with the ramp's fraction bits; [cutoff_bits]
   are kept. A level is 1/16 octave: 256 units of 1/4096. *)
let cutoff_bits = 8
let level = 1 lsl cutoff_bits
let below_middle_cut = 2 (* attenuation per cutoff unit below the middle: 1/8 octave a level *)
let resonance_fade_levels = 16
let resonance_floor = 31743 (* Munt LA32WaveGenerator.cpp:298: the resonance below the middle *)
let pulse_middle = 128
let pulse_top = 255
let pulse_octave_units = 64 (* 1/4096 octave per pulse width unit above the middle *)

(* Resonance 1-31: (32 - r) quarter octaves down; it decays by
   [resonance_decay r x decay_per_unit] a quarter sine, a little faster
   below zero. *)
let resonance_top = 32
let resonance_step = T.octave / 4
let decay_per_unit = 256
let decay_extra_below = 64

(* PCM codes: a size of 2^((m - 32787) / 2048) of full *)
let pcm_sign = 0x8000
let pcm_magnitude = 0x7FFF
let pcm_log_offset = 32787
let pcm_log_scale = 2

type synth = {
  sawtooth : bool;
  pulse_shift : int; (* 1/4096 octave the pulse width takes off the high stretch *)
  resonance_cut : int;
  decay : int; (* per quarter above zero *)
  mutable phase : int;
  mutable step : int;
  mutable stretch : int;
  mutable high : int;
  mutable low : int;
  mutable square_cut : int;
  mutable resonance_extra : int;
  mutable resonance_fade : int; (* Q30 *)
}

type pcm = {
  rom : Midi_mt32_rom.t;
  address : int;
  length : int;
  looped : bool;
  interpolated : bool;
  mutable position : int; (* samples, [pcm_bits] fraction bits *)
  mutable rate : int;
}

type source = Idle | Synth of synth | Pcm of pcm
type t = { mutable source : source; mutable attenuation : int }

let create () = { source = Idle; attenuation = 0 }
let active t = match t.source with Idle -> false | Synth _ | Pcm _ -> true
let is_pcm t = match t.source with Pcm _ -> true | Idle | Synth _ -> false
let stop t = t.source <- Idle

(* Past [T.silence] every sample is 0; keeping the attenuation there
   keeps the sums it enters in range. *)
let set_attenuation t a =
  if a < 0 then invalid_arg "Midi_mt32_wave.set_attenuation: negative";
  t.attenuation <- min a T.silence

let set_pitch t p =
  let p = max 0 (min pitch_max p) in
  match t.source with
  | Idle -> ()
  | Synth s -> s.step <- synth_step p
  | Pcm w -> w.rate <- pcm_step p

(* The shape of the square wave and the resonance's fade for a cutoff,
   in levels with [cutoff_bits] fraction bits. *)
let shape s c =
  let middle = cutoff_middle * level in
  let over = max 0 (c - middle) in
  (* each level above the middle: quarter sines 1/16 octave shorter *)
  let k = ratio_of_pitch over asr (32 - stretch_bits) in
  let total = k lsl stretch_bits in
  let flat = total - (4 * quarter) in
  (* The high stretch never outgrows [flat]: above the middle [flat]
     exceeds twice [high] less 2^16, and [over] of 1 already makes
     [flat] 2^32 (2^(1/4096) - 1), about 726000. *)
  let high =
    if over > s.pulse_shift then max 0 ((ratio_of_pitch (over - s.pulse_shift) asr 1) - (2 * quarter)) else 0
  in
  s.stretch <- k;
  s.high <- high;
  s.low <- flat - high;
  s.square_cut <- below_middle_cut * max 0 (middle - c);
  if c < middle then begin
    s.resonance_extra <- resonance_floor + s.square_cut;
    s.resonance_fade <- q30
  end
  else begin
    s.resonance_extra <- 0;
    let fade_span = resonance_fade_levels * level in
    s.resonance_fade <-
      (if over >= fade_span then q30 else Midi_tables.sin_q30 (over * (Midi_tables.turn / 4) / fade_span))
  end

let set_cutoff t c =
  match t.source with
  | Idle | Pcm _ -> ()
  | Synth s ->
    let c = c asr (Midi_mt32_ramp.fraction_bits - cutoff_bits) in
    shape s (max 0 (min (cutoff_max * level) c))

let start_synth t ~sawtooth ~pulse_width ~resonance =
  if pulse_width < 0 || pulse_width > pulse_top then invalid_arg "Midi_mt32_wave.start_synth: pulse width";
  if resonance < 1 || resonance >= resonance_top then invalid_arg "Midi_mt32_wave.start_synth: resonance";
  let s =
    {
      sawtooth;
      pulse_shift = max 0 (pulse_width - pulse_middle) * pulse_octave_units;
      resonance_cut = (resonance_top - resonance) * resonance_step;
      decay = T.resonance_decay resonance * decay_per_unit;
      phase = 0;
      step = synth_step 0;
      stretch = 0;
      high = 0;
      low = 0;
      square_cut = 0;
      resonance_extra = 0;
      resonance_fade = 0;
    }
  in
  shape s 0;
  t.source <- Synth s;
  t.attenuation <- 0

let start_pcm t rom (w : Midi_mt32_rom.wave) ~interpolated =
  if w.address + w.length > Midi_mt32_rom.pcm_words rom then invalid_arg "Midi_mt32_wave.start_pcm: wave of another ROM";
  t.source <-
    Pcm
      {
        rom;
        address = w.address;
        length = w.length;
        looped = w.looped;
        interpolated;
        position = 0;
        rate = pcm_step 0;
      };
  t.attenuation <- 0

(* a quarter sine over [0, quarter) *)
let sine x = Midi_tables.sin_q30 (x asr phase_to_sine)
let cosine x = Midi_tables.cos_q30 (x asr phase_to_sine)
(* The chip keeps a sign and a size, so a negative sample is rounded
   towards zero as a positive one is. *)
let scale_to_full v = if v < 0 then -((-v * top) asr 30) else (v * top) asr 30

let synth_sample t s =
  let x = (s.phase * s.stretch) lsr stretch_bits in
  let rise = 2 * quarter + s.high in
  (* the square wave's value, where the resonance sine stands in its
     half, which half, and the fade under the quarter sines *)
  let square, res_pos, below, window =
    if x < rise then
      if x < quarter then (sine x, x, false, sine x)
      else if x < quarter + s.high then (q30, x, false, q30)
      else
        let c = cosine (x - quarter - s.high) in
        (c, x, false, mul c c)
    else
      let n = x - rise in
      if n < quarter then (-sine n, n, true, sine n)
      else if n < quarter + s.low then (-q30, n, true, q30)
      else
        let c = cosine (n - quarter - s.low) in
        (-c, n, true, mul c c)
  in
  let res_phase = (res_pos asr phase_to_sine) + if below then half_turn else 0 in
  let decay_rate = if below then s.decay + decay_extra_below else s.decay in
  let decay = (res_pos * decay_rate) asr 30 in
  let resonance = mul (mul (Midi_tables.sin_q30 res_phase) window) s.resonance_fade in
  let square, resonance =
    if s.sawtooth then
      let c = Midi_tables.cos_q30 (s.phase asr phase_to_sine) in
      (mul square c, mul resonance c)
    else (square, resonance)
  in
  let square_gain = T.gain_q30 (t.attenuation + s.square_cut) in
  let resonance_gain = T.gain_q30 (t.attenuation + s.resonance_cut + s.resonance_extra + decay) in
  s.phase <- (s.phase + s.step) land turn_mask;
  scale_to_full (mul square square_gain) + (2 * scale_to_full (mul resonance resonance_gain))

let pcm_value t w i =
  let code = Midi_mt32_rom.pcm_word w.rom (w.address + i) in
  let size = scale_to_full (T.gain_q30 ((pcm_log_scale * (pcm_log_offset - (code land pcm_magnitude))) + t.attenuation)) in
  if code land pcm_sign <> 0 then -size else size

let pcm_sample t w =
  let i = w.position lsr pcm_bits in
  let first = pcm_value t w i in
  let v =
    if not w.interpolated then first
    else
      let second =
        if i + 1 < w.length then pcm_value t w (i + 1) else if w.looped then pcm_value t w (i + 1 - w.length) else 0
      in
      first + (((second - first) * (w.position land ((1 lsl pcm_bits) - 1))) asr pcm_bits)
  in
  w.position <- w.position + w.rate;
  let finish = w.length lsl pcm_bits in
  if w.position < finish then v
  else if w.looped then begin
    w.position <- w.position - finish;
    v
  end
  else begin
    (* the chip stops the wave before its output is read: the step that
       passes the end is already silent (Munt LA32WaveGenerator.cpp:225-232, 416-419) *)
    t.source <- Idle;
    0
  end

let ring_bits = 14
let ring_sign = 1 lsl (ring_bits - 1)
let ring_mask = (1 lsl ring_bits) - 1
let wrap v = ((v land ring_mask) lxor ring_sign) - ring_sign
let ring a b = (wrap a * wrap b) asr full_bits

let next t = match t.source with Idle -> 0 | Synth s -> synth_sample t s | Pcm w -> pcm_sample t w
