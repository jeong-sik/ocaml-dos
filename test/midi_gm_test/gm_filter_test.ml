(* RFC 0009 stage 3: the voice's filter (8.1.3, 9.1.3), through the
   device and by itself. *)

open Gm_fixture

let cc74 = 0x80 lor 74
let cc71 = 0x80 lor 71

let rms_of ?(key = 60) ?(s = 0.05) b =
  let gm = device_of b in
  on gm key;
  skip gm (seconds s);
  rms (mono (render gm (seconds 0.5)))

let fc_of_hz hz = Float.to_int (Float.round (1200. *. Float.log2 (hz /. 8.1757989156)))

(* ---------- the response ---------- *)

let test_response () =
  let level_of prog key =
    let gm = device () in
    program gm prog;
    on gm key;
    skip gm (seconds 0.05);
    rms (mono (render gm (seconds 0.2)))
  in
  (* cutoff 6000 cents, 262 Hz; key 96 plays 3528 Hz, near four octaves
     above, where two poles take about 48 dB off *)
  let open96 = level_of 1 96 and shut = level_of 4 96 in
  check (Printf.sprintf "far above the cutoff is 40 dB down (%.1f dB)" (20. *. Float.log10 (shut /. open96)))
    (shut < open96 /. 100.);
  let open_ = level_of 1 24 and shut24 = level_of 4 24 in
  close "two octaves below the cutoff passes" shut24 open_ ~rel:0.06;
  (* at the cutoff: 3 dB down with no resonance; r cB above the DC gain,
     itself r/2 cB down, with resonance r (8.1.3: 9) *)
  let fc = fc_of_hz sine_hz in
  let open60 = rms_of (single ()) in
  let at_cutoff q = rms_of (single ~igens:[ (S.gen_filter_fc, fc); (S.gen_filter_q, q) ] ()) /. open60 in
  close "no resonance: 3 dB down at the cutoff" (at_cutoff 0) (db (-3.01)) ~rel:2e-2;
  close "resonance 100: 5 dB up at the cutoff" (at_cutoff 100) (db 5.) ~rel:3e-2;
  close "resonance 300: 15 dB up" (at_cutoff 300) (db 15.) ~rel:3e-2;
  (* resonance 200 rings 12 ms a time constant at 262 Hz: 0.2 s settles it *)
  let dc q = steady_level ~s:0.2 ~b:(single ~sample:const ~igens:[ (S.gen_filter_fc, 6000); (S.gen_filter_q, q) ] ()) 60 in
  close "no resonance passes DC whole" (dc 0) settled ~rel:5e-3;
  close "resonance 200 takes DC 10 dB down" (dc 200) (settled *. db (-10.)) ~rel:5e-3;
  (* the modulation envelope (at full sustain) and LFO move the cutoff *)
  let moved gens = rms_of ~key:96 (single ~igens:((S.gen_filter_fc, 6000) :: gens) ()) in
  close "modEnvToFilterFc +6000 opens the filter" (moved [ (S.gen_mod_env_to_fc, 6000) ]) open96 ~rel:5e-2;
  check "modLfoToFilterFc +6000 opens it part of the time"
    (moved [ (S.gen_mod_lfo_to_fc, 6000) ] > 10. *. shut);
  (* a sine 6 steps high through resonance 480 at its cutoff keeps its
     share of a loud one: the filter scales the input by its -24 dB DC
     gain to 1/256 of a step, not to a whole step (16 of the sine's) *)
  let through amp =
    let points = B.sine ~period:sine_period ~cycles:200 ~amp in
    rms_of ~s:1. (single ~sample:(B.sample ~loop:(0, Array.length points) points)
                    ~igens:[ (S.gen_filter_fc, fc); (S.gen_filter_q, 480) ] ())
  in
  close "a quiet sine through a high resonance keeps its level" (through 6 /. through level)
    (6. /. Float.of_int level) ~rel:0.1

(* ---------- controllers and notes ---------- *)

let test_controllers () =
  (* a controller that closes an open filter mid-note: CC74 to the
     cutoff, -6000 cents at full, from the open 13500 *)
  let gm = device_of (single ~sample:const ~imods:[ B.modulator cc74 S.gen_filter_fc (-6000) ] ()) in
  on gm 60;
  skip gm (seconds 0.05);
  let before = now gm in
  cc gm 74 127;
  let after = mono (render gm 64) in
  check (Printf.sprintf "a cutoff a controller lowers keeps a still level (%g, low %d)" before
           (Array.fold_left min max_int after))
    (Array.for_all (fun v -> Float.of_int v > 0.98 *. before) after);
  (* CC71 to the resonance, +480 cB at full, from 0 and back: the filter
     runs from the note's start, so the DC gain glides to -24 dB and back
     instead of jumping there; at Q 251 the ring at the open cutoff
     (19.9 kHz, 0.4 of the rate) is gone in 4 ms *)
  let gm = device_of (single ~sample:const ~imods:[ B.modulator cc71 S.gen_filter_q 480 ] ()) in
  on gm 60;
  skip gm (seconds 0.05);
  let before = now gm in
  (* the step from the last sample before the controller counts too *)
  let last = ref (Float.to_int before) in
  let biggest_step () =
    let a = mono (render gm 2000) in
    let big = ref 0 in
    Array.iter (fun v -> big := max !big (abs (v - !last)); last := v) a;
    Float.of_int !big
  in
  (* a still input through Q 251 near the top of the band circles its
     level by a percent or two in the rounding: take the mean *)
  let mean_of n =
    let a = mono (render gm n) in
    last := a.(n - 1);
    Float.of_int (Array.fold_left ( + ) 0 a) /. Float.of_int n
  in
  cc gm 71 127;
  let up = biggest_step () in
  let raised = mean_of 1000 in
  cc gm 71 0;
  let down = biggest_step () in
  check (Printf.sprintf "a resonance a controller raises glides (step %g of %g)" up before) (up < 0.1 *. before);
  check (Printf.sprintf "and lowers (step %g of %g)" down before) (down < 0.1 *. before);
  (* CC71 127 is 127/128 of the amount (8.2.4) *)
  close "resonance 476 takes DC 23.8 dB down" raised (before *. db (-24. *. 127. /. 128.)) ~rel:1e-2;
  (* the same with the controller as the amount source of a constant *)
  let gm =
    device_of (single ~sample:const ~imods:[ B.modulator ~amount_src:cc71 one S.gen_filter_q 480 ] ())
  in
  on gm 60;
  cc gm 71 127;
  skip gm 2000;
  let mean_of n = Array.fold_left ( + ) 0 (mono (render gm n)) |> Float.of_int |> fun s -> s /. Float.of_int n in
  close "an amount source counts as a controller" (mean_of 1000) raised ~rel:1e-2;
  (* each kind of source that moves mid-note, to the resonance: the
     filter runs from the note's start only if the source counts *)
  let moved ?(setup = fun _ -> ()) src move =
    let gm = device_of (single ~sample:const ~imods:[ B.modulator src S.gen_filter_q 480 ] ()) in
    setup gm;
    on gm 60;
    skip gm (seconds 0.05);
    let still = now gm in
    move gm;
    skip gm 2000;
    let a = mono (render gm 1000) in
    Float.of_int (Array.fold_left ( + ) 0 a) /. 1000. /. still
  in
  let cut = db (-24. *. 127. /. 128.) in
  let channel_pressure = 13 and key_pressure = 10 and wheel_bipolar = 0x020E and wheel_sensitivity = 16 in
  close "channel pressure moves the filter" (moved channel_pressure (fun gm -> ev gm (P.Channel_pressure { channel = 0; pressure = 127 }))) cut ~rel:2e-2;
  close "key pressure moves it" (moved key_pressure (fun gm -> ev gm (P.Key_pressure { channel = 0; key = 60; pressure = 127 }))) cut ~rel:2e-2;
  close "the wheel moves it" (moved wheel_bipolar (fun gm -> bend gm 16383)) (db (-24.)) ~rel:2e-2;
  let rpn_range gm semitones = cc gm 101 0; cc gm 100 0; cc gm 6 semitones; cc gm 38 0 in
  close "the wheel's range moves it" (moved ~setup:(fun gm -> rpn_range gm 0) wheel_sensitivity (fun gm -> cc gm 6 127))
    cut ~rel:2e-2;
  (* a controller to the envelope's and the LFO's reach into the cutoff:
     CC16, -9000 cents at full, from the open 13500. The quietest and
     loudest 10 ms of a quarter second once it has moved: the envelope (at
     full sustain) holds the cutoff at 4500 cents, 111 Hz, two octaves
     under the 441 Hz sine, all the time; the LFO (8.2 Hz) part of it. *)
  let reach dest =
    let gm = device_of (single ~imods:[ B.modulator (0x80 lor 16) dest (-9000) ] ()) in
    on gm 60;
    skip gm (seconds 0.05);
    let open_ = rms (mono (render gm (seconds 0.01))) in
    cc gm 16 127;
    skip gm (seconds 0.01);
    let windows = List.init 25 (fun _ -> rms (mono (render gm (seconds 0.01))) /. open_) in
    (List.fold_left Float.min Float.infinity windows, List.fold_left Float.max 0. windows)
  in
  let _, env_high = reach S.gen_mod_env_to_fc and lfo_low, lfo_high = reach S.gen_mod_lfo_to_fc in
  check (Printf.sprintf "a controller to modEnvToFilterFc holds the filter down (%.1f dB at most)"
           (20. *. Float.log10 env_high)) (env_high < 0.1);
  check (Printf.sprintf "a controller to modLfoToFilterFc moves it part of the time (%.1f to %.1f dB)"
           (20. *. Float.log10 lfo_low) (20. *. Float.log10 lfo_high)) (lfo_low < 0.3 && lfo_high > 0.9);
  (* CC74 to the cutoff, -9000 cents: 4500 cents is 110 Hz, two octaves
     under the 441 Hz sine *)
  let gm = device_of (single ~imods:[ B.modulator cc74 S.gen_filter_fc (-9000) ] ()) in
  on gm 60;
  skip gm (seconds 0.05);
  let open_ = rms (mono (render gm (seconds 0.1))) in
  cc gm 74 127;
  skip gm (seconds 0.05);
  let shut = rms (mono (render gm (seconds 0.1))) in
  check (Printf.sprintf "a cutoff a controller lowers takes effect (%.1f dB)" (20. *. Float.log10 (shut /. open_)))
    (shut < open_ /. 10.);
  (* a voice used again starts its filter at rest: a note of +level
     through 46 Hz leaves the filter charged, the next note of -level on
     the same voice must not start above 0 *)
  let charged sign = B.sample ~loop:(100, 1900) (constant (sign * level) 2000) in
  let zone_at key sample =
    B.zone ~gens:[ keys key key; (S.gen_sample_modes, 1); (S.gen_filter_fc, 1500) ] sample
  in
  let b =
    parse_or_fail
      (B.build [ charged 1; charged (-1) ]
         [ { B.i_global = None; i_zones = [ zone_at 60 0; zone_at 62 1 ] } ]
         [ { B.bank = 0; program = 0; p_global = None; p_zones = [ B.zone 0 ] } ])
  in
  let gm = device_of b in
  on gm 60;
  skip gm (seconds 0.05);
  off gm 60;
  skip gm (seconds 0.2);
  checki "the first note is over" (Midi_gm.sounding gm) 0;
  on gm 62;
  let start = mono (render gm 400) in
  check (Printf.sprintf "a filter starts each note at rest (high %d)" (Array.fold_left max min_int start))
    (Array.for_all (fun v -> v <= 0) start)

(* ---------- the filter by itself ---------- *)

let test_glide () =
  (* the filter by itself at 0.45 of the rate, where it follows its input
     within a few samples (ringing at the cutoff, so a block's mean is
     taken): resonance 100 has a DC gain of -5 dB *)
  let f = Midi_svf.create () in
  let top = (1 lsl 32) / 100 * 45 in
  let run n =
    let y = ref 0 in
    for _ = 1 to n do y := Midi_svf.run f level done;
    Float.of_int !y
  in
  let block_mean () =
    let sum = ref 0 in
    for _ = 1 to Midi_gm_voice.block do sum := !sum + Midi_svf.run f level done;
    Float.of_int !sum /. Float.of_int Midi_gm_voice.block
  in
  let cut = Float.of_int level *. db (-5.) in
  Midi_svf.set f ~turns:top ~q_cb_q8:(100 * 256) ~glide:Midi_gm_voice.block;
  close "the first set takes its DC gain at once" (block_mean ()) cut ~rel:2e-2;
  ignore (run 1000);
  Midi_svf.set f ~turns:top ~q_cb_q8:0 ~glide:Midi_gm_voice.block;
  let mid = run (Midi_gm_voice.block / 2) in
  check (Printf.sprintf "a new DC gain glides (%g half way)" mid)
    (mid > cut +. (0.3 *. (Float.of_int level -. cut)) && mid < cut +. (0.7 *. (Float.of_int level -. cut)));
  close "and lands on it" (run 200) (Float.of_int level) ~rel:1e-6;
  Midi_svf.reset f;
  Midi_svf.set f ~turns:top ~q_cb_q8:(100 * 256) ~glide:Midi_gm_voice.block;
  close "after a reset the next set takes it at once" (block_mean ()) cut ~rel:2e-2;
  ignore (run 1000);
  Midi_svf.set f ~turns:top ~q_cb_q8:0 ~glide:Midi_gm_voice.block;
  ignore (run 4);
  Midi_svf.reset f;
  close "a reset ends a glide at its target" (run 200) (Float.of_int level) ~rel:1e-6

(* ---------- bounds ---------- *)

let test_bounds () =
  (* a resonant cutoff swept 12000 cents at 110 Hz stays near the
     resonance's own gain: 15 dB over the DC gain's -15 dB *)
  let swept q =
    let gm =
      device_of
        (single
           ~igens:[ (S.gen_filter_fc, 7500); (S.gen_filter_q, q); (S.gen_mod_lfo_to_fc, 12000);
                    (S.gen_mod_lfo_freq, 4500) ]
           ())
    in
    on gm 60;
    on gm 72;
    peak (mono (render gm (seconds 0.5)))
  in
  let full = Float.of_int level *. 2. /. headroom in
  check "a swept resonance 300 stays bounded" (Float.of_int (swept 300) < 2. *. full);
  check "a swept resonance 960 stays bounded" (Float.of_int (swept 960) < 8. *. full);
  (* the cutoff falls 6000 cents in one block: the filter rings at its new
     cutoff, a little over the level before (1.22 times here), with no
     burst *)
  let gm =
    device_of
      (single ~igens:[ (S.gen_filter_fc, 12000); (S.gen_filter_q, 100) ]
         ~imods:[ B.modulator cc74 S.gen_filter_fc (-6000) ] ())
  in
  on gm 60;
  skip gm (seconds 0.05);
  let before = peak (mono (render gm 2000)) in
  cc gm 74 127;
  let during = peak (mono (render gm 2000)) in
  check (Printf.sprintf "a cutoff jump makes no burst (%d after %d)" during before) (2 * during <= 3 * before)

let run () =
  test_response ();
  test_controllers ();
  test_glide ();
  test_bounds ()
