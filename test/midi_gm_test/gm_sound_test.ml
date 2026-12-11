(* RFC 0009 stage 3: what a SoundFont 2 voice sounds like. Pitch,
   level, the envelopes, the loop and the address offsets, the filter;
   each generator and modulator tested by a change a wrong reading would
   miss. *)

open Gm_fixture

let const = looped (constant level 2000)
let at a s = Float.of_int a.(seconds s)
let pitch0 b key = pitch ~b ~prog:0 key
let cents c = Float.pow 2. (c /. 1200.)

(* ---------- pitch ---------- *)

let test_pitch () =
  close "the root key plays the sample's own pitch" (pitch 60) sine_hz ~rel:1e-4;
  close "an octave up" (pitch 72) (2. *. sine_hz) ~rel:1e-4;
  close "a fifth down" (pitch 53) (sine_hz *. cents (-700.)) ~rel:1e-4;
  (* full bend at the default 2 semitones: 8191/8192 of 200 cents *)
  close "full bend up" (pitch ~setup:(fun gm -> bend gm 16383) 60) (sine_hz *. cents (200. *. 8191. /. 8192.)) ~rel:1e-4;
  close "full bend down" (pitch ~setup:(fun gm -> bend gm 0) 60) (sine_hz *. cents (-200.)) ~rel:1e-4;
  let rpn gm n v =
    cc gm 101 0;
    cc gm 100 n;
    cc gm 6 v
  in
  close "bend range 12 by RPN 0" (pitch ~setup:(fun gm -> rpn gm 0 12; bend gm 0) 60) (sine_hz /. 2.) ~rel:1e-4;
  close "coarse tuning +12 by RPN 2" (pitch ~setup:(fun gm -> rpn gm 2 76) 60) (2. *. sine_hz) ~rel:1e-4;
  close "overridingRootKey 72: key 72 plays the sample's pitch"
    (pitch0 (single ~igens:[ (S.gen_root_key, 72) ] ()) 72) sine_hz ~rel:1e-4;
  close "keynum 72: key 60 plays as 72" (pitch0 (single ~igens:[ (S.gen_keynum, 72) ] ()) 60) (2. *. sine_hz) ~rel:1e-4;
  close "a preset cannot set keynum" (pitch0 (single ~pgens:[ (S.gen_keynum, 72) ] ()) 60) sine_hz ~rel:1e-4;
  close "scale tuning 50: an octave up is a tritone"
    (pitch0 (single ~igens:[ (S.gen_scale_tuning, 50) ] ()) 72) (sine_hz *. cents 600.) ~rel:1e-4;
  close "coarse tune +12" (pitch0 (single ~igens:[ (S.gen_coarse_tune, 12) ] ()) 60) (2. *. sine_hz) ~rel:1e-4;
  close "fine tune -50" (pitch0 (single ~igens:[ (S.gen_fine_tune, -50) ] ()) 60) (sine_hz *. cents (-50.)) ~rel:1e-4;
  close "a preset's coarse tune adds to the instrument's"
    (pitch0 (single ~igens:[ (S.gen_coarse_tune, 12) ] ~pgens:[ (S.gen_coarse_tune, -5) ] ()) 60)
    (sine_hz *. cents 700.) ~rel:1e-4;
  (* the modulation envelope is at its full sustain after 2 ms *)
  close "modEnvToPitch 1200 at a full sustain"
    (pitch0 (single ~igens:[ (S.gen_mod_env_to_pitch, 1200) ] ()) 60) (2. *. sine_hz) ~rel:1e-4;
  close "modEnvToPitch 1200 at a sustain 50% down"
    (pitch0 (single ~igens:[ (S.gen_mod_env_to_pitch, 1200); (menv + 4, 500) ] ()) 60) (sine_hz *. cents 600.)
    ~rel:1e-4

(* each cycle's own frequency: a cycle is 2% of the LFO's period, so the
   extremes stand within 0.1% of the LFO's *)
let swing_of ?(b = bank) ?(prog = 1) setup =
  let gm = device_of b in
  program gm prog;
  on gm 60;
  setup gm;
  skip gm (seconds 0.02);
  swing (mono (render gm (seconds 1.0)))

let test_vibrato () =
  (* CC1 drives the vibrato LFO 50 cents at full (8.4.4): 127/128 of it *)
  let depth = 50. *. 127. /. 128. in
  let hi, lo = swing_of (fun gm -> cc gm 1 127) in
  close "vibrato reaches its top" hi (sine_hz *. cents depth) ~rel:3e-3;
  close "vibrato reaches its bottom" lo (sine_hz *. cents (-.depth)) ~rel:3e-3;
  let hi, _ = swing_of (fun gm -> ev gm (P.Channel_pressure { channel = 0; pressure = 127 })) in
  close "channel pressure on a sounding note drives the vibrato" hi (sine_hz *. cents depth) ~rel:3e-3;
  let hi, lo = swing_of ~b:(single ~igens:[ (S.gen_mod_lfo_to_pitch, 100) ] ()) ~prog:0 (fun _ -> ()) in
  close "modLfoToPitch 100 up" hi (sine_hz *. cents 100.) ~rel:3e-3;
  close "and down" lo (sine_hz *. cents (-100.)) ~rel:3e-3;
  let hi, lo = swing_of ~b:(single ~igens:[ (S.gen_vib_lfo_to_pitch, 100) ] ()) ~prog:0 (fun _ -> ()) in
  close "vibLfoToPitch 100 up" hi (sine_hz *. cents 100.) ~rel:3e-3;
  close "and down" lo (sine_hz *. cents (-100.)) ~rel:3e-3;
  (* reset all controllers brings a bent note back *)
  let gm = device () in
  program gm 1;
  on gm 60;
  bend gm 0;
  skip gm (seconds 0.02);
  cc gm 121 0;
  skip gm (seconds 0.02);
  close "CC121 returns the bend to the centre" (frequency (mono (render gm (seconds 0.3)))) sine_hz ~rel:1e-4

(* ---------- levels ---------- *)

let level_of ?(vel = 127) b = steady_level ~b ~prog:0 ~vel 60
let one = 0 (* the modulator source "no controller": 1 *)
let to_atten amount = B.modulator one S.gen_attenuation amount

let test_levels () =
  close "a note settles at CC7's default level" (steady_level 60) settled ~rel:5e-3;
  let with_cc ccn v =
    let gm = device () in
    cc gm ccn v;
    on gm 60;
    skip gm (seconds 0.05);
    now gm
  in
  close "CC7 at 64" (with_cc 7 64) (Float.of_int level *. db (cc7_db 64) /. headroom) ~rel:5e-3;
  close "CC11 at 64 on top of CC7's 100" (with_cc 11 64) (settled *. db (cc7_db 64)) ~rel:5e-3;
  (* velocity to attenuation, 8.4.1: the same concave curve *)
  close "velocity 64" (steady_level ~vel:64 60) (settled *. db (cc7_db 64)) ~rel:5e-3;
  close "a velocity generator overrides the note's"
    (level_of (single ~sample:const ~igens:[ (S.gen_velocity, 64) ] ())) (settled *. db (cc7_db 64)) ~rel:5e-3;
  close "a preset's global attenuation adds 20 dB" (steady_level ~prog:5 60) (settled /. 10.) ~rel:5e-3;
  close "a preset's attenuation adds to the instrument's"
    (level_of (single ~sample:const ~igens:[ (S.gen_attenuation, 100) ] ~pgens:[ (S.gen_attenuation, 200) ] ()))
    (settled *. db (-30.)) ~rel:1e-2;
  let pan v =
    let gm = device () in
    cc gm 10 v;
    on gm 60;
    skip gm (seconds 0.05);
    last (render gm 1)
  in
  let l, r = pan 0 in
  check (Printf.sprintf "CC10 at 0 is all left (%d, %d)" l r) (r = 0 && l > 0);
  let l, r = pan 127 in
  check (Printf.sprintf "CC10 at 127 is all right (%d, %d)" l r) (l = 0 && r > 0);
  let l, r = pan 64 in
  check (Printf.sprintf "CC10 at 64 is the middle (%d, %d)" l r) (abs (l - r) <= 1);
  (* master volume, F0 7F dev 04 01 lsb msb F7: 2000h of 3FFFh *)
  let gm = device () in
  ev gm (P.Sysex "\x7F\x7F\x04\x01\x00\x40");
  on gm 60;
  skip gm (seconds 0.05);
  close "master volume at half" (now gm) (settled *. 8192. /. 16383.) ~rel:5e-3

let test_modulator_levels () =
  let lv ?iglobal ?(imods = []) ?pglobal ?(pmods = []) ?vel () =
    level_of ?vel (single ~sample:const ?iglobal ~imods ?pglobal ~pmods ())
  in
  close "an instrument modulator" (lv ~imods:[ to_atten 200 ] ()) (settled *. db (-20.)) ~rel:5e-3;
  close "an instrument's global modulator" (lv ~iglobal:(B.global ~mods:[ to_atten 200 ] ()) ()) (settled *. db (-20.))
    ~rel:5e-3;
  close "the local one replaces an identical global one"
    (lv ~iglobal:(B.global ~mods:[ to_atten 200 ] ()) ~imods:[ to_atten 100 ] ()) (settled *. db (-10.)) ~rel:5e-3;
  close "a preset modulator adds to an identical instrument one"
    (lv ~imods:[ to_atten 100 ] ~pmods:[ to_atten 200 ] ()) (settled *. db (-30.)) ~rel:1e-2;
  close "a preset's global modulator" (lv ~pglobal:(B.global ~mods:[ to_atten 200 ] ()) ()) (settled *. db (-20.))
    ~rel:5e-3;
  close "the preset's local one replaces its global one"
    (lv ~pglobal:(B.global ~mods:[ to_atten 200 ] ()) ~pmods:[ to_atten 100 ] ()) (settled *. db (-10.)) ~rel:5e-3;
  (* velocity to attenuation is 0502h to 48 (8.4.1): an identical one of
     amount 0 takes it away *)
  close "an identical modulator replaces a default"
    (lv ~imods:[ B.modulator 0x0502 S.gen_attenuation 0 ] ~vel:64 ()) settled ~rel:5e-3;
  (* modLfoToVolume: the LFO rises from 0 after its 1 ms delay and peaks a
     quarter period on (8.176 Hz: 30.6 ms); 100 cB louder there, 100 cB
     softer at three quarters *)
  let gm = device_of (single ~sample:const ~igens:[ (S.gen_attenuation, 200); (S.gen_mod_lfo_to_volume, 100) ] ()) in
  on gm 60;
  let a = mono (render gm (seconds 0.1)) in
  let quarter = 1. /. (4. *. 8.1758) in
  close "modLfoToVolume raises the level as the LFO rises" (at a (0.001 +. quarter)) (settled *. db (-10.)) ~rel:3e-2;
  close "and lowers it as the LFO falls" (at a (0.001 +. (3. *. quarter))) (settled *. db (-30.)) ~rel:3e-2

(* ---------- envelopes ---------- *)

let test_envelope () =
  (* attack 0.5 s straight in amplitude, decay 100 dB in 0.5 s to a
     20 dB sustain, release 100 dB in 0.5 s (8.1.2: 34-38) *)
  let gm = device () in
  program gm 3;
  on gm 60;
  let a = mono (render gm (seconds 1.0)) in
  let attack_end = 0.5 +. 0.001 (* after the 1 ms default delay *) in
  close "half way up the attack" (at a (attack_end /. 2.)) (settled /. 2.) ~rel:1e-2;
  close "10 dB into the decay" (at a (attack_end +. 0.001 +. 0.05)) (settled *. db (-10.)) ~rel:2e-2;
  close "at the sustain level" (at a 0.9) (settled /. 10.) ~rel:1e-2;
  off gm 60;
  let r = mono (render gm (seconds 0.1)) in
  close "20 dB into the release" (Float.of_int (last r)) (settled /. 100.) ~rel:5e-2;
  (* 76 dB more to the 96 dB end: 0.38 s after the note off *)
  skip gm (seconds 0.26);
  checki "sounding just before the end" (Midi_gm.sounding gm) 1;
  skip gm (seconds 0.04);
  checki "done after 96 dB" (Midi_gm.sounding gm) 0;
  (* hold 1 s, then a decay of 100 dB a second to silence; delay, attack
     and the first hold each take their 1 ms default *)
  let env ?(key = 60) gens =
    let gm = device_of (single ~sample:const ~igens:((vol + 4, 1440) :: gens) ()) in
    on gm key;
    mono (render gm (seconds 1.2))
  in
  let a = env [ (vol + 2, one_second); (vol + 3, one_second) ] in
  close "the hold keeps the peak" (at a 0.9) settled ~rel:1e-2;
  close "then the decay" (at a 1.102) (settled *. db (-10.)) ~rel:3e-2;
  (* keynumToVolEnvHold 100: 100 timecents a key below 60, so key 72's
     hold is half a second and key 48's two *)
  let by_key key = env ~key [ (vol + 2, one_second); (vol + 6, 100); (vol + 3, one_second) ] in
  close "key 72 holds half a second" (at (by_key 72) 0.75) (settled *. db (-24.8)) ~rel:5e-2;
  close "key 48 holds two" (at (by_key 48) 0.75) settled ~rel:1e-2;
  (* keynumToVolEnvDecay 100: key 72 decays 100 dB in half a second *)
  let a = env ~key:72 [ (vol + 3, one_second); (vol + 7, 100) ] in
  close "key 72 decays twice as fast" (at a 0.103) (settled *. db (-20.)) ~rel:5e-2

(* ---------- loops and offsets ---------- *)

let sounding_after b s ?(off_at = 0.) () =
  let gm = device_of b in
  on gm 60;
  if off_at > 0. then begin
    skip gm (seconds off_at);
    off gm 60
  end;
  skip gm (seconds (s -. off_at));
  Midi_gm.sounding gm

let test_loops () =
  let soon prog s =
    let gm = device () in
    program gm prog;
    on gm 60;
    skip gm (seconds s);
    Midi_gm.sounding gm
  in
  checki "a one-shot sample still plays at 0.09 s" (soon 2 0.09) 1;
  checki "and stops at its end (0.1 s)" (soon 2 0.11) 0;
  checki "a looped sample plays on" (soon 0 1.0) 1;
  checki "an instrument's global zone gives the loop" (soon 7 1.0) 1;
  checki "a preset cannot take the loop away" (soon 6 1.0) 1;
  close "the loop keeps the level" (steady_level ~prog:0 60) settled ~rel:5e-3;
  (* mode 3 loops until the note off, then plays out to the sample's end;
     mode 1 loops through a release of a second *)
  let mode m = single ~sample:const ~modes:m ~igens:[ (vol + 5, one_second) ] () in
  checki "mode 1 loops through the release" (sounding_after (mode 1) 0.15 ~off_at:0.05 ()) 1;
  checki "mode 3 plays out after the note off" (sounding_after (mode 3) 0.15 ~off_at:0.05 ()) 0;
  checki "mode 3 loops before it" (sounding_after (mode 3) 0.15 ()) 1;
  (* 0.1 s of points, played once: offsets move its ends *)
  let short = B.sample (constant level (bank_rate / 10)) in
  let once gens = single ~sample:short ~modes:0 ~igens:gens () in
  checki "start offset +0.05 s ends early" (sounding_after (once [ (S.gen_start_offset, bank_rate / 20) ]) 0.07 ()) 0;
  checki "end offset -0.05 s ends early" (sounding_after (once [ (S.gen_end_offset, -bank_rate / 20) ]) 0.07 ()) 0;
  checki "and plays until then" (sounding_after (once [ (S.gen_end_offset, -bank_rate / 20) ]) 0.04 ()) 1;
  (* 40000 points (0.91 s): a coarse offset is 32768 points, leaving 7232 (0.164 s) *)
  let long gens = single ~sample:(B.sample (constant level 40000)) ~modes:0 ~igens:gens () in
  checki "start coarse +1" (sounding_after (long [ (S.gen_start_coarse, 1) ]) 0.2 ()) 0;
  checki "end coarse -1" (sounding_after (long [ (S.gen_end_coarse, -1) ]) 0.2 ()) 0;
  checki "end coarse -1 plays until then" (sounding_after (long [ (S.gen_end_coarse, -1) ]) 0.12 ()) 1;
  (* a loop over a positive half and a negative half: the loop offsets
     keep one half *)
  let halves n = Array.init (2 * n) (fun i -> if i < n then level else -level) in
  let signs n gens s =
    let gm = device_of (single ~sample:(B.sample ~loop:(0, 2 * n) (halves n)) ~igens:gens ()) in
    on gm 60;
    skip gm (seconds s);
    (* longer than the whole loop, 2n points at 44100 Hz *)
    let a = mono (render gm (seconds (Float.of_int (2 * n) /. Float.of_int bank_rate))) in
    (Array.for_all (fun v -> v > 0) a, Array.for_all (fun v -> v < 0) a)
  in
  check "loop start offset keeps the second half" (snd (signs 1000 [ (S.gen_loop_start_offset, 1000) ] 0.1));
  check "loop end offset keeps the first half" (fst (signs 1000 [ (S.gen_loop_end_offset, -1000) ] 0.1));
  check "loop start coarse keeps the second half" (snd (signs 32768 [ (S.gen_loop_start_coarse, 1) ] 1.6));
  check "loop end coarse keeps the first half" (fst (signs 32768 [ (S.gen_loop_end_coarse, -1) ] 0.8))

(* ---------- the filter ---------- *)

let rms_of ?(key = 60) ?(s = 0.05) b =
  let gm = device_of b in
  on gm key;
  skip gm (seconds s);
  rms (mono (render gm (seconds 0.5)))

let fc_of_hz hz = Float.to_int (Float.round (1200. *. Float.log2 (hz /. 8.1757989156)))

let test_filter () =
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
  (* a controller that turns the filter on mid-note: CC74 to the cutoff,
     -6000 cents at full, from the open 13500 *)
  let cc74 = 0x80 lor 74 in
  let gm = device_of (single ~sample:const ~imods:[ B.modulator cc74 S.gen_filter_fc (-6000) ] ()) in
  on gm 60;
  skip gm (seconds 0.05);
  let before = now gm in
  cc gm 74 127;
  let after = mono (render gm 64) in
  check (Printf.sprintf "a filter coming in mid-note keeps the level (%g, low %d)" before
           (Array.fold_left min max_int after))
    (Array.for_all (fun v -> Float.of_int v > 0.98 *. before) after);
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
  test_pitch ();
  test_vibrato ();
  test_levels ();
  test_modulator_levels ();
  test_envelope ();
  test_loops ();
  test_filter ()
