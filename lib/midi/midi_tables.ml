(* Integer tables. See midi_tables.mli. *)

let q30 = 1 lsl 30
let q32 = 1 lsl 32
let q16 = 1 lsl 16
let frac_bits = 8
let frac_mask = (1 lsl frac_bits) - 1

let cents_per_octave = 1200
let max_octaves = 24
let silent_cb = 1440
let cb_per_decade = 200 (* amplitude: 20 dB a decade, 10 cB a dB *)

let margin = ref 0.5

(* Rounds [x], keeping track of how close it came to a half. *)
let round_noting x =
  let f = x -. Float.of_int (Float.to_int (Float.floor x)) in
  margin := Float.min !margin (Float.abs (f -. 0.5));
  Float.to_int (Float.round x)

(* 2^(i / 1200) in Q30, i = 0..1200 *)
let pow2_table =
  Array.init (cents_per_octave + 1) (fun i ->
      round_noting (Float.pow 2. (Float.of_int i /. Float.of_int cents_per_octave) *. Float.of_int q30))

(* 10^(-i / 200) in Q30, i = 0..1440 *)
let gain_table =
  Array.init (silent_cb + 1) (fun i ->
      round_noting (Float.pow 10. (-.Float.of_int i /. Float.of_int cb_per_decade) *. Float.of_int q30))

(* The SoundFont 2 controller curves (8.2.4), in Q16 over a controller of
   0-127. The concave curve is the decibel curve of 9.5.2's pictures:
   960 cB times it, for a velocity counted down from 127, is
   40 log10(velocity / 127) dB. It reaches 1 only at 127, where the
   logarithm has no value. The convex curve is the concave one turned
   end for end. *)
let curve_steps = 127
let concave_scale = 40. /. 96.

let concave_table =
  Array.init (curve_steps + 1) (fun v ->
      if v = curve_steps then q16
      else
        let x = -.concave_scale *. Float.log10 (Float.of_int (curve_steps - v) /. Float.of_int curve_steps) in
        round_noting (x *. Float.of_int q16))

let convex_table = Array.init (curve_steps + 1) (fun v -> q16 - concave_table.(curve_steps - v))

(* A quarter turn of sine in Q30, [sine_quarter] steps *)
let sine_quarter = 1 lsl 14

let sine_table =
  Array.init (sine_quarter + 1) (fun i ->
      round_noting (Float.sin (Float.pi /. 2. *. Float.of_int i /. Float.of_int sine_quarter) *. Float.of_int q30))

let rounding_margin () = !margin

let floor_div a b = if a >= 0 then a / b else -((-a + b - 1) / b)

let interpolate table i frac = table.(i) + (((table.(i + 1) - table.(i)) * frac) asr frac_bits)

let octave_and_rest cents =
  let oct = floor_div cents cents_per_octave in
  (oct, cents - (oct * cents_per_octave))

let ratio_q32 ~cents_q8 =
  let oct, rest = octave_and_rest (cents_q8 asr frac_bits) in
  if oct < -max_octaves || oct >= max_octaves then invalid_arg "Midi_tables.ratio_q32: out of range";
  let v = interpolate pow2_table rest (cents_q8 land frac_mask) in
  (* Q30 to Q32 is two more bits; each octave one more *)
  let shift = oct + 2 in
  if shift >= 0 then v lsl shift else v asr -shift

let gain_q30 ~cb_q8 =
  if cb_q8 <= 0 then q30
  else
    let whole = cb_q8 asr frac_bits in
    if whole >= silent_cb then 0 else interpolate gain_table whole (cb_q8 land frac_mask)

let samples_of_timecents ~rate tc =
  let oct, rest = octave_and_rest tc in
  if oct < -max_octaves || oct >= max_octaves then
    invalid_arg "Midi_tables.samples_of_timecents: out of range";
  (* rate x 2^(rest / 1200) in Q30, then 2^oct: a right shift of 30 - oct,
     at least 7 here *)
  let x = rate * pow2_table.(rest) in
  let shift = 30 - oct in
  (x + (1 lsl (shift - 1))) asr shift

let concave_q16 v = concave_table.(v)
let convex_q16 v = convex_table.(v)

let turn_bits = 16
let turn = 1 lsl turn_bits

let sin_q30 phase =
  let p = phase land (turn - 1) in
  let quarter = p lsr (turn_bits - 2) and i = p land (sine_quarter - 1) in
  match quarter with
  | 0 -> sine_table.(i)
  | 1 -> sine_table.(sine_quarter - i)
  | 2 -> -sine_table.(i)
  | _ -> -sine_table.(sine_quarter - i)

let cos_q30 phase = sin_q30 (phase + (turn / 4))

(* The attenuation whose gain is [g]: the gain table falls with the
   attenuation, so a binary search over 1/256 cB finds the smallest
   attenuation whose gain is at most [g]. *)
let cb_q8_of_gain g =
  if g >= q30 then 0
  else if g <= 0 then silent_cb lsl frac_bits
  else
    let rec go lo hi = if lo >= hi then lo else
        let mid = (lo + hi) / 2 in
        if gain_q30 ~cb_q8:mid <= g then go lo mid else go (mid + 1) hi
    in
    go 0 (silent_cb lsl frac_bits)
