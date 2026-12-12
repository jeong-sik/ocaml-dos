(* An MT-32 timbre. See midi_mt32_timbre.mli. *)

type mix = Sum | Ring_and_first | Ring | Split
type structure = { first_pcm : bool; second_pcm : bool; mix : mix }

(* The 13 structures: S synthesised, P PCM; Munt Part.cpp:31-39 *)
let structures =
  [|
    { first_pcm = false; second_pcm = false; mix = Sum };
    { first_pcm = false; second_pcm = false; mix = Ring_and_first };
    { first_pcm = true; second_pcm = false; mix = Sum };
    { first_pcm = true; second_pcm = false; mix = Ring_and_first };
    { first_pcm = false; second_pcm = true; mix = Ring_and_first };
    { first_pcm = true; second_pcm = true; mix = Sum };
    { first_pcm = true; second_pcm = true; mix = Ring_and_first };
    { first_pcm = false; second_pcm = false; mix = Split };
    { first_pcm = true; second_pcm = true; mix = Split };
    { first_pcm = false; second_pcm = false; mix = Ring };
    { first_pcm = true; second_pcm = false; mix = Ring };
    { first_pcm = false; second_pcm = true; mix = Ring };
    { first_pcm = true; second_pcm = true; mix = Ring };
  |]

let structure n = structures.(max 0 (min (Array.length structures - 1) n))

type wg = {
  coarse : int;
  fine : int;
  pitch_keyfollow : int;
  bender : bool;
  waveform : int;
  pcm_wave : int;
  pulse_width : int;
  pulse_velocity : int;
}

type pitch_env = { depth : int; velocity : int; time_keyfollow : int; times : int array; levels : int array }
type pitch_lfo = { rate : int; lfo_depth : int; modulation : int }

type tvf = {
  cutoff : int;
  resonance : int;
  keyfollow : int;
  bias_point : int;
  bias_level : int;
  env_depth : int;
  env_velocity : int;
  depth_keyfollow : int;
  time_keyfollow : int;
  tvf_times : int array;
  tvf_levels : int array;
}

type tva = {
  level : int;
  tva_velocity : int;
  bias_point1 : int;
  bias_level1 : int;
  bias_point2 : int;
  bias_level2 : int;
  tva_time_keyfollow : int;
  time_velocity : int;
  tva_times : int array;
  tva_levels : int array;
}

type partial = { wg : wg; pitch_env : pitch_env; pitch_lfo : pitch_lfo; tvf : tvf; tva : tva }

type t = {
  name : string;
  pairs : structure * structure;
  plays : bool array;
  sustains : bool;
  partials : partial array;
}

let name_size = 10
let common_size = 14
let partial_size = 58
let partials = 4
let size = common_size + (partials * partial_size)

(* The ranges of the fields (Munt Structures.h:47-109) *)
let percent = 100
let point_max = 127
let keyfollow_max = 16
let time_keyfollow_max = 4
let switch_max = 1
let coarse_max = 96 (* C1-C9 *)
let waveform_max = 3 (* bit 0 sawtooth, bit 1 the second PCM bank *)
let pcm_max = 127
let signed_7_max = 14 (* -7 to +7 *)
let depth_max = 10
let resonance_max = 30
let tva_bias_level_max = 12 (* -12 to 0 *)
let structure_max = 12
let partial_bits_max = 0x0F

(* The manual gives 0-3. Munt's comment says 0-100 (Structures.h:70),
   and its note says the CM-32L's limit table clips it to 3 while the
   first MT-32s do something else for 4 and up (TVP.cpp:144-145). Not
   checked with a real control ROM's limit table. *)
let pitch_velocity_max = 3

(* Reads fields one after another from [at], each clamped to its top. *)
type reader = { s : string; mutable at : int }

let byte r top =
  let v = min top (Char.code r.s.[r.at]) in
  r.at <- r.at + 1;
  v

let bytes r n top = Array.init n (fun _ -> byte r top)

let wg r =
  let coarse = byte r coarse_max in
  let fine = byte r percent in
  let pitch_keyfollow = byte r keyfollow_max in
  let bender = byte r switch_max = 1 in
  let waveform = byte r waveform_max in
  let pcm_wave = byte r pcm_max in
  let pulse_width = byte r percent in
  let pulse_velocity = byte r signed_7_max in
  { coarse; fine; pitch_keyfollow; bender; waveform; pcm_wave; pulse_width; pulse_velocity }

let pitch_env r =
  let depth = byte r depth_max in
  let velocity = byte r pitch_velocity_max in
  let time_keyfollow = byte r time_keyfollow_max in
  let times = bytes r 4 percent in
  let levels = bytes r 5 percent in
  { depth; velocity; time_keyfollow; times; levels }

let pitch_lfo r =
  let rate = byte r percent in
  let lfo_depth = byte r percent in
  let modulation = byte r percent in
  { rate; lfo_depth; modulation }

let tvf r =
  let cutoff = byte r percent in
  let resonance = byte r resonance_max in
  let keyfollow = byte r keyfollow_max in
  let bias_point = byte r point_max in
  let bias_level = byte r signed_7_max in
  let env_depth = byte r percent in
  let env_velocity = byte r percent in
  let depth_keyfollow = byte r time_keyfollow_max in
  let time_keyfollow = byte r time_keyfollow_max in
  let tvf_times = bytes r 5 percent in
  let tvf_levels = bytes r 4 percent in
  {
    cutoff;
    resonance;
    keyfollow;
    bias_point;
    bias_level;
    env_depth;
    env_velocity;
    depth_keyfollow;
    time_keyfollow;
    tvf_times;
    tvf_levels;
  }

let tva r =
  let level = byte r percent in
  let tva_velocity = byte r percent in
  let bias_point1 = byte r point_max in
  let bias_level1 = byte r tva_bias_level_max in
  let bias_point2 = byte r point_max in
  let bias_level2 = byte r tva_bias_level_max in
  let tva_time_keyfollow = byte r time_keyfollow_max in
  let time_velocity = byte r time_keyfollow_max in
  let tva_times = bytes r 5 percent in
  let tva_levels = bytes r 4 percent in
  {
    level;
    tva_velocity;
    bias_point1;
    bias_level1;
    bias_point2;
    bias_level2;
    tva_time_keyfollow;
    time_velocity;
    tva_times;
    tva_levels;
  }

let partial r =
  let wg = wg r in
  let pitch_env = pitch_env r in
  let pitch_lfo = pitch_lfo r in
  let tvf = tvf r in
  let tva = tva r in
  { wg; pitch_env; pitch_lfo; tvf; tva }

let parse s at =
  if at < 0 || at + size > String.length s then invalid_arg "Midi_mt32_timbre.parse: too short";
  let name = String.sub s at name_size in
  let r = { s; at = at + name_size } in
  let first = structure (byte r structure_max) in
  let second = structure (byte r structure_max) in
  let mute = byte r partial_bits_max in
  let sustains = byte r switch_max = 0 in
  let partials = Array.init partials (fun _ -> partial r) in
  { name; pairs = (first, second); plays = Array.init 4 (fun i -> (mute lsr i) land 1 = 1); sustains; partials }
