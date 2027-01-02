(* The YM3812's fixed numbers. See dos_opl_tables.mli. *)

(* Both tables come from their formulas. Every entry lies at least 3e-4
   away from a rounding boundary, so any IEEE libm gives the same
   integers. *)
let log_sin_table =
  Array.init 256 (fun i ->
      let x = (float_of_int i +. 0.5) *. Float.pi /. 512. in
      int_of_float (Float.round (-.Float.log2 (sin x) *. 256.)))

(* 2 ** (i / 256) - 1, in 1024ths: the fraction of an octave above 1 *)
let exp_table =
  Array.init 256 (fun i -> int_of_float (Float.round ((Float.pow 2. (float_of_int i /. 256.) -. 1.) *. 1024.)))

let log_sin i = log_sin_table.(i)

let exp_unit = 1024
let exp_silent_shift = 13 (* 4094 lsr 12 = 0 already; past 12 nothing is left *)

let exp_out l ~negative =
  let shift = l lsr 8 in
  if shift >= exp_silent_shift then 0
  else
    let full = (exp_unit + exp_table.(255 - (l land 0xFF))) * 2 in
    (if negative then -full else full) asr shift

let multiple_x2_table = [| 1; 2; 4; 6; 8; 10; 12; 14; 16; 18; 20; 20; 24; 24; 30; 30 |]
let multiple_x2 mult = multiple_x2_table.(mult land 0xF)

(* Table 3-5's row for block 7 in 0.375 dB, the unit that keeps every entry
   whole (21 dB = 56). *)
let ksl_block7 = [| 0; 24; 32; 37; 40; 43; 45; 47; 48; 50; 51; 52; 53; 54; 55; 56 |]
let steps_per_ksl_unit = 2  (* 0.375 dB / 0.1875 dB *)
let steps_per_octave = 16   (* 3 dB *)
let top_block = 7

let key_scale_level ~block ~fnum =
  max 0 ((steps_per_ksl_unit * ksl_block7.((fnum lsr 6) land 0xF)) - (steps_per_octave * (top_block - block)))

(* Rates are [4 * hi + lo]. Up to hi 12 the envelope may move one step on
   every 2^(12 - hi)th sample; which of eight such chances move is the
   pattern of [lo], 4 to 7 of them. From hi 13 it moves on every sample, 1
   or 2 steps (hi 13) or 2 or 4 (hi 14), the larger on [lo]/4 of the
   samples; hi 15 moves 4. *)
let one_step_patterns =
  [| [| 0; 1; 0; 1; 0; 1; 0; 1 |];
     [| 0; 1; 0; 1; 1; 1; 0; 1 |];
     [| 0; 1; 1; 1; 0; 1; 1; 1 |];
     [| 0; 1; 1; 1; 1; 1; 1; 1 |] |]

let double_patterns =
  [| [| 0; 0; 0; 0; 0; 0; 0; 0 |];
     [| 0; 0; 0; 1; 0; 0; 0; 1 |];
     [| 0; 1; 0; 1; 0; 1; 0; 1 |];
     [| 0; 1; 1; 1; 0; 1; 1; 1 |] |]

let every_sample_hi = 12
let fastest_hi = 15
let fastest_steps = 4

let rate_steps ~rate ~counter =
  if rate <= 0 then 0
  else
    let hi = Int.min fastest_hi (rate lsr 2) and lo = rate land 3 in
    if hi <= every_sample_hi then
      let shift = every_sample_hi - hi in
      if counter land ((1 lsl shift) - 1) <> 0 then 0
      else one_step_patterns.(lo).((counter lsr shift) land 7)
    else if hi = fastest_hi then fastest_steps
    else
      let base = 1 lsl (hi - every_sample_hi - 1) in
      base + (base * double_patterns.(lo).(counter land 7))
