(* Integer tables of the MT-32 model. See midi_mt32_tables.mli. *)

let octave_bits = 12
let octave = 1 lsl octave_bits
let q30 = Midi_tables.q30
let silent_octaves = 30
let silence = silent_octaves * octave

let margin = ref 0.5

(* What rounding [x] to the nearest integer keeps, and how close [x]
   came to a half. *)
let round_noting x =
  let f = x -. Float.floor x in
  margin := Float.min !margin (Float.abs (f -. 0.5));
  Float.to_int (Float.round x)

(* What rounding [x] down or up keeps, and how close [x] came to a whole
   number. Only for an [x] that is not a whole number by construction:
   those are computed exactly instead. *)
let to_whole_noting round x =
  let f = x -. Float.floor x in
  margin := Float.min !margin (Float.min f (1. -. f));
  Float.to_int (round x)

let floor_noting = to_whole_noting Float.floor
let ceil_noting = to_whole_noting Float.ceil
let is_power_of_two x = x land (x - 1) = 0

(* the exponent of a power of two *)
let log2_exact x =
  let rec go k = if 1 lsl k >= x then k else go (k + 1) in
  go 0

(* 2^(-i / 4096) in Q30 over one octave *)
let gain_fraction =
  Array.init octave (fun i -> round_noting (Float.pow 2. (-.Float.of_int i /. Float.of_int octave) *. Float.of_int q30))

let gain_q30 a =
  if a < 0 then invalid_arg "Midi_mt32_tables.gain_q30: negative attenuation"
  else
    let whole = a lsr octave_bits in
    if whole >= silent_octaves then 0 else gain_fraction.(a land (octave - 1)) asr whole

let speeds = 128
let speed_offset = 24
let speed_per_octave = 8

(* The chip keeps 2^(k/8), k 0-7, with [speed_fraction_bits] fraction
   bits, shifts it by the whole octaves of the speed, adds 1/8 and drops
   the fraction (Munt LA32Ramp.cpp:86-97, "very accurate" against
   recordings). *)
let speed_fraction_bits = 12
let eighth_bits = 3

let speed_fractions =
  Array.init speed_per_octave (fun k ->
      round_noting
        (Float.pow 2. (Float.of_int k /. Float.of_int speed_per_octave) *. Float.of_int (1 lsl speed_fraction_bits)))

let ramp_steps =
  let shift = speed_fraction_bits - (speed_offset / speed_per_octave) in
  Array.init speeds (fun n ->
      let x = speed_fractions.(n mod speed_per_octave) lsl (n / speed_per_octave) in
      (x + (1 lsl (shift - eighth_bits))) lsr shift)

let ramp_step n = ramp_steps.(n)

(* 64 + 8 log2 x: whole at a power of two, rounded up between *)
let time_base = 64
let time_per_octave = 8
let level_count = 256

let time_logs =
  Array.init level_count (fun x ->
      if x = 0 then time_base
      else if is_power_of_two x then time_base + (time_per_octave * log2_exact x)
      else ceil_noting (Float.of_int time_base +. (Float.of_int time_per_octave *. Float.log2 (Float.of_int x))))

let time_log x = time_logs.(x)

let level_max = 255
let volume_steps = 101

(* (2 - log10 (v + 1)) x 128 + 1 rounded down: whole where v + 1 is a
   power of ten (1, 10, 100) *)
let levels_per_decade = 128
let level_decades = 2

let level_cuts =
  Array.init volume_steps (fun v ->
      let cut =
        match v + 1 with
        | 1 -> (level_decades * levels_per_decade) + 1
        | 10 -> ((level_decades - 1) * levels_per_decade) + 1
        | 100 -> 1
        | n ->
          floor_noting
            (((Float.of_int level_decades -. Float.log10 (Float.of_int n)) *. Float.of_int levels_per_decade) +. 1.)
      in
      min cut level_max)

let level_cut v = level_cuts.(v)

let master_top = 106.31
let master_per_octave = 16.

(* never whole: 106.31 less a multiple of 16 at a power of two, irrational
   between *)
let master_cuts =
  Array.init volume_steps (fun v ->
      if v = 0 then level_max
      else floor_noting (master_top -. (master_per_octave *. Float.log2 (Float.of_int v))))

let master_cut v = master_cuts.(v)

let pulse_top = 255
let percent = 100
let pulse_width p = ((p * pulse_top) + (percent / 2)) / percent

(* Data of the device, as Munt gives it *)

let bias_amps = [| 255; 187; 137; 100; 74; 54; 40; 29; 21; 15; 10; 5; 0 |]
let bias_amp l = bias_amps.(l)
let bias_cutoffs = [| 85; 42; 21; 16; 10; 5; 2; 0; -2; -5; -10; -16; -21; -74; -85 |]
let bias_cutoff l = bias_cutoffs.(l)
let cutoff_keyfollows = [| -21; -10; -5; 0; 2; 5; 8; 10; 13; 16; 18; 21; 26; 32; 42; 21; 21 |]
let cutoff_keyfollow k = cutoff_keyfollows.(k)

let pitch_keyfollows =
  [| -8192; -4096; -2048; 0; 1024; 2048; 3072; 4096; 5120; 6144; 7168; 8192; 10240; 12288; 16384; 8198; 8226 |]

let pitch_keyfollow k = pitch_keyfollows.(k)
let pitch_divisors = [| 34078; 37162; 40526; 44194; 48194; 52556; 57312; 62499 |]
let pitch_divisor i = pitch_divisors.(i)
let resonance_decays = [| 31; 16; 12; 8; 5; 3; 2; 1 |]
let resonance_group = 4
let resonance_decay r = resonance_decays.(r / resonance_group)
let pan_masters = [| 0; 0; 0; 0; 0; 0; 0; 0; 1; 2; 3; 4; 5; 6; 7 |]
let pan_slaves = [| 0; 1; 2; 3; 4; 5; 6; 7; 7; 7; 7; 7; 7; 7; 7 |]
let pan_master p = pan_masters.(p)
let pan_slave p = pan_slaves.(p)

let pan_steps = 14
let pan_full = 8192
let pan_factor i = ((2 * i * pan_full) + pan_steps) / (2 * pan_steps)

let middle_c = 60
let semitones = 12

(* (key - 60) x 4096 / 12 is never a half (4096 / 12 = 1024 / 3) *)
let key_pitch key =
  let d = key - middle_c in
  let m = ((2 * abs d * octave) + semitones) / (2 * semitones) in
  if d < 0 then -m else m

let rounding_margin () = !margin
