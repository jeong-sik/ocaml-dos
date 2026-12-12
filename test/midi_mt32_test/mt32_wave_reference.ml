(* The LA32 model's synthesised wave against a floating-point reading
   of its description. *)

open Mt32_fixture
module T = Midi_mt32_tables
module W = Midi_mt32_wave

(* The synthesised wave with the model's constants, as RFC 0009
   「LA32 모형」 states them, in floating point, one sample at a time: phase [ph] in turns, the period
   stretched by [k] into quarter sines (1/4 each) and flat stretches.
   The resonance is a sine of the stretched position that starts again
   at each half with that half's sign, under the window of the square's
   quarter sines (rising: sine, falling: cosine squared), decaying by
   [256 x resonance_decay r] (+64 below zero) 1/4096 octaves a quarter,
   (32 - r)/4 octaves down, faded in over the 16 levels above the middle
   and 31743 + 1/8 octave a level down below it. It counts double.
   The phase step and the stretch are the documented 2^(p/4096 - 16)
   turns and 2^(over/4096) at Midi_tables' precision, so that steep
   edges do not show a drift of the phase. *)
let reference ~sawtooth ~pulse_width ~resonance ~pitch ~cut ~attenuation n =
  let tau = 2. *. Float.pi in
  let ratio p = Midi_tables.ratio_q32 ~cents_q8:(75 * p) in
  let step = ratio (pitch - (16 * T.octave)) in
  let ph = Float.of_int (n * step land ((1 lsl 32) - 1)) /. (2. ** 32.) in
  let over_units = max 0 (cut - 128) * 256 in
  let over = Float.of_int over_units in
  let k = Float.of_int (ratio over_units asr 16) /. 65536. in
  let shift = Float.of_int (max 0 (pulse_width - 128) * 64) in
  let high = if over > shift then Float.max 0. ((2. ** ((over -. shift) /. 4096.) /. 2.) -. 0.5) else 0. in
  let low = k -. 1. -. high in
  let x = ph *. k in
  let below = x >= 0.5 +. high in
  let pos = if below then x -. 0.5 -. high else x in
  let flat = if below then low else high in
  let shape, window =
    if pos < 0.25 then (Float.sin (tau *. pos), Float.sin (tau *. pos))
    else if pos < 0.25 +. flat then (1., 1.)
    else
      let c = Float.cos (tau *. (pos -. 0.25 -. flat)) in
      (c, c *. c)
  in
  let sign = if below then -1. else 1. in
  let rate = Float.of_int ((256 * T.resonance_decay resonance) + if below then 64 else 0) in
  let decay = 4. *. pos *. rate in
  let under = Float.of_int (max 0 (128 - cut) * 2 * 256) in
  let fade =
    if cut < 128 || over >= 16. *. 256. then 1. else Float.sin (Float.pi /. 2. *. over /. (16. *. 256.))
  in
  let extra = if cut < 128 then 31743. +. under else 0. in
  let saw = if sawtooth then Float.cos (tau *. ph) else 1. in
  let gain a = 2. ** (-.(Float.of_int attenuation +. a) /. 4096.) in
  let square = sign *. shape *. saw *. gain under in
  let res = sign *. Float.sin (tau *. pos) *. window *. fade *. saw in
  8191. *. (square +. (2. *. res *. gain (Float.of_int ((32 - resonance) * 1024) +. extra +. decay)))

(* The integer model rounds the square, the resonance and their gains
   apart, and reads Midi_tables' sine at 2^14 points a quarter: with the
   resonance at twice 8191, about 4 units. *)
let tolerance = 5.

let run () =
  List.iter
    (fun (name, sawtooth, pulse_width, resonance, pitch, cut, attenuation) ->
      let w = W.create () in
      W.start_synth w ~sawtooth ~pulse_width ~resonance;
      W.set_pitch w pitch;
      W.set_cutoff w (cut lsl Midi_mt32_ramp.fraction_bits);
      W.set_attenuation w attenuation;
      let worst = ref 0. in
      for n = 0 to 3999 do
        let want = reference ~sawtooth ~pulse_width ~resonance ~pitch ~cut ~attenuation n in
        worst := Float.max !worst (Float.abs (Float.of_int (W.next w) -. want))
      done;
      check (Printf.sprintf "against the description: %s (worst %.1f)" name !worst) (!worst <= tolerance))
    [
      ("resonance 31, cutoff 176", false, 0, 31, 22000, 176, 0);
      ("fading in at cutoff 136", false, 0, 31, 22000, 136, 0);
      ("below the middle", false, 0, 27, 22000, 100, 500);
      ("resonance just below the middle", false, 0, 31, 22000, 127, 0);
      ("sawtooth, pulse width 200", true, 200, 20, 26000, 200, 300);
      ("top cutoff, pulse width 255", false, 255, 31, 18000, 240, 2000);
      ("resonance 5, cutoff 150", false, 0, 5, 30000, 150, 0);
      ("resonance 1, cutoff 129", false, 0, 1, 37133, 129, 4096);
    ]
