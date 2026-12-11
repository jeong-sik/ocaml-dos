(* RFC 0009 stage 3: the General MIDI device playing a SoundFont 2 bank.
   Every bank here is built by the test (Sf2_builder); no sound bank is
   read from disk. Pitches are measured from zero crossings, levels from
   a constant sample, so each check compares the output with the
   specification's arithmetic, not with a recording. *)

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

let checki name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %d want %d\n%!" name got want
  end

(* [got] within [rel] of [want], as a share of [want] *)
let close name got want ~rel =
  if Float.abs (got -. want) > Float.abs want *. rel then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %g want %g (+-%g%%)\n%!" name got want (rel *. 100.)
  end

module B = Sf2_builder
module S = Midi_sf2
module P = Midi_parser

let rate = 49716
let bank_rate = 44100
let level = 16000
let seconds s = Float.to_int (s *. Float.of_int rate)

(* ---------- the bank ---------- *)

let looped points = { B.points; rate = bank_rate; root = 60; loop = (100, Array.length points - 100) }
let constant v n = Array.make n v

(* a sine of 100 points: 441 Hz at its root key *)
let sine_period = 100
let sine_hz = Float.of_int bank_rate /. Float.of_int sine_period

let samples =
  [ looped (constant level 2000);                                         (* 0 *)
    { B.points = B.sine ~period:sine_period ~cycles:200 ~amp:level; rate = bank_rate; root = 60;
      loop = (0, sine_period * 200) };                                    (* 1 *)
    looped (constant (-level / 2) 2000);                                  (* 2 *)
    { B.points = constant level (bank_rate / 10); rate = bank_rate; root = 60; loop = (0, 0) } (* 3: 0.1 s *) ]

let loop_mode = (S.gen_sample_modes, 1)
let zone ?(gens = []) target = { B.gens; target }
let keys lo hi = (S.gen_key_range, lo lor (hi lsl 8))
let vels lo hi = (S.gen_vel_range, lo lor (hi lsl 8))
let vol = S.gen_vol_env_delay (* delay, attack, hold, decay, sustain, release follow *)

let instruments =
  [ { B.i_global = None; i_zones = [ zone ~gens:[ loop_mode ] 0 ] };                       (* 0 constant *)
    { i_global = None; i_zones = [ zone ~gens:[ loop_mode ] 1 ] };                         (* 1 sine *)
    { i_global = None;                                                                     (* 2 drums *)
      i_zones =
        [ zone ~gens:[ keys 36 36; loop_mode ] 2;
          zone ~gens:[ keys 42 42; loop_mode; (S.gen_exclusive_class, 1) ] 2;
          zone ~gens:[ keys 46 46; loop_mode; (S.gen_exclusive_class, 1) ] 2 ] };
    { i_global = None; i_zones = [ zone 3 ] };                                             (* 3 one shot *)
    { i_global = None;                                                                     (* 4 envelope *)
      i_zones =
        [ zone ~gens:[ loop_mode; (vol + 1, -1200); (vol + 3, -1200); (vol + 4, 200); (vol + 5, -1200) ] 0 ] };
    { i_global = None; i_zones = [ zone ~gens:[ loop_mode; (S.gen_filter_fc, 6000) ] 1 ] }; (* 5 filter *)
    { i_global = Some [ loop_mode ];                                                       (* 6 key split *)
      i_zones = [ zone ~gens:[ keys 0 59 ] 0; zone ~gens:[ keys 60 127 ] 2 ] };
    { i_global = Some [ loop_mode ];                                                       (* 7 velocity split *)
      i_zones = [ zone ~gens:[ vels 0 63 ] 0; zone ~gens:[ vels 64 127 ] 2 ] } ]

let preset ?(bank = 0) ?global ?(gens = []) program inst =
  { B.bank; program; p_global = global; p_zones = [ zone ~gens inst ] }

let presets =
  [ preset 0 0; preset 1 1; preset ~bank:128 0 2; preset 2 3; preset 3 4; preset 4 5;
    preset ~global:[ (S.gen_attenuation, 200) ] 5 0;        (* 20 dB below program 0 *)
    preset ~gens:[ (S.gen_sample_modes, 0) ] 6 0;           (* a preset may not set the loop *)
    preset 7 6; preset 8 7;
    preset ~bank:8 1 0 ]                                    (* bank 8 program 1: the constant *)

let file = B.build samples instruments presets

let bank =
  match S.parse file with
  | Ok b -> b
  | Error e -> failwith ("the test bank does not parse: " ^ e)

(* ---------- playing ---------- *)

let device () = Midi_gm.create ~rate bank
let ev gm e = Midi_gm.event gm e
let on gm ?(ch = 0) ?(vel = 127) key = ev gm (P.Note_on { channel = ch; key; velocity = vel })
let off gm ?(ch = 0) key = ev gm (P.Note_off { channel = ch; key; velocity = 64 })
let cc gm ?(ch = 0) controller value = ev gm (P.Control { channel = ch; controller; value })
let program gm ?(ch = 0) p = ev gm (P.Program { channel = ch; program = p })
let bend gm ?(ch = 0) value = ev gm (P.Pitch_bend { channel = ch; value })

let render gm n =
  Array.init n (fun _ ->
      Midi_gm.render gm;
      (Midi_gm.left gm, Midi_gm.right gm))

let mono a = Array.map (fun (l, r) -> l + r) a
let last a = a.(Array.length a - 1)
let skip gm n = ignore (render gm n)

(* the level a note of the constant sample settles at: 16000 through
   CC7's default 100 (40 log10 (100/127) dB, 8.4.5) and the output's
   12 dB of headroom *)
let cc7_db v = 40. *. Float.log10 (Float.of_int v /. 127.)
let headroom = 4.
let settled = Float.of_int level *. Float.pow 10. (cc7_db 100 /. 20.) /. headroom

let steady_level ?(ch = 0) ?(vel = 127) ?(prog = 0) key =
  let gm = device () in
  program gm ~ch prog;
  on gm ~ch ~vel key;
  skip gm (seconds 0.05);
  Float.of_int (last (mono (render gm 1)))

(* rising zero crossings, placed between samples by a straight line *)
let crossings a =
  let c = ref [] in
  for i = 1 to Array.length a - 1 do
    if a.(i - 1) < 0 && a.(i) >= 0 then
      c := (Float.of_int (i - 1) +. (Float.of_int (-a.(i - 1)) /. Float.of_int (a.(i) - a.(i - 1)))) :: !c
  done;
  Array.of_list (List.rev !c)

let frequency a =
  let c = crossings a in
  let n = Array.length c in
  if n < 2 then 0. else Float.of_int (n - 1) *. Float.of_int rate /. (c.(n - 1) -. c.(0))

let pitch ?(setup = fun _ -> ()) ?(prog = 1) key =
  let gm = device () in
  program gm prog;
  setup gm;
  on gm key;
  skip gm (seconds 0.02);
  frequency (mono (render gm (seconds 0.5)))

let rms a =
  Float.sqrt (Array.fold_left (fun s v -> s +. (Float.of_int v *. Float.of_int v)) 0. a /. Float.of_int (Array.length a))

(* ---------- the bank file ---------- *)

let test_parse () =
  checki "presets" (Array.length (S.presets bank)) (List.length presets);
  checki "instruments" (Array.length (S.instruments bank)) (List.length instruments);
  checki "samples" (Array.length (S.samples bank)) (List.length samples);
  check "bank 128 program 0 is found" (S.find_preset bank ~bank:128 ~program:0 <> None);
  check "bank 0 program 9 is not" (S.find_preset bank ~bank:0 ~program:9 = None);
  let i6 = (S.instruments bank).(6) in
  check "a first zone without a sample is global" (i6.global <> None && Array.length i6.zones = 2);
  let refused name s = check name (match S.parse s with Error _ -> true | Ok _ -> false) in
  refused "an empty file is refused" "";
  refused "a cut file is refused" (String.sub file 0 (String.length file - 30));
  refused "version 3 is refused" (B.build ~version:3 samples instruments presets);
  refused "a zone pointing past the samples is refused"
    (B.build samples [ { B.i_global = None; i_zones = [ zone 9 ] } ] [ preset 0 0 ])

(* ---------- pitch ---------- *)

let test_pitch () =
  close "the root key plays the sample's own pitch" (pitch 60) sine_hz ~rel:1e-4;
  close "an octave up" (pitch 72) (2. *. sine_hz) ~rel:1e-4;
  close "a fifth down" (pitch 53) (sine_hz *. Float.pow 2. (-7. /. 12.)) ~rel:1e-4;
  (* full bend at the default 2 semitones: 8191/8192 of 200 cents *)
  close "full bend up"
    (pitch ~setup:(fun gm -> bend gm 16383) 60)
    (sine_hz *. Float.pow 2. (200. *. 8191. /. 8192. /. 1200.))
    ~rel:1e-4;
  close "full bend down" (pitch ~setup:(fun gm -> bend gm 0) 60) (sine_hz *. Float.pow 2. (-200. /. 1200.)) ~rel:1e-4;
  let rpn gm n v =
    cc gm 101 0;
    cc gm 100 n;
    cc gm 6 v
  in
  close "bend range 12 by RPN 0"
    (pitch ~setup:(fun gm -> rpn gm 0 12; bend gm 0) 60)
    (sine_hz /. 2.) ~rel:1e-4;
  close "coarse tuning +12 by RPN 2" (pitch ~setup:(fun gm -> rpn gm 2 76) 60) (2. *. sine_hz) ~rel:1e-4;
  (* CC1 drives the vibrato LFO 50 cents at full (8.4.4): 127/128 of it *)
  let gm = device () in
  program gm 1;
  cc gm 1 127;
  on gm 60;
  skip gm (seconds 0.02);
  (* each cycle's own frequency: a cycle is 2% of the LFO's period, so
     the extremes stand within 0.1% of the LFO's *)
  let c = crossings (mono (render gm (seconds 1.0))) in
  let hz = Array.init (Array.length c - 1) (fun i -> Float.of_int rate /. (c.(i + 1) -. c.(i))) in
  let hi = Array.fold_left Float.max 0. hz and lo = Array.fold_left Float.min infinity hz in
  let depth = 50. *. 127. /. 128. in
  close "vibrato reaches its top" hi (sine_hz *. Float.pow 2. (depth /. 1200.)) ~rel:3e-3;
  close "vibrato reaches its bottom" lo (sine_hz *. Float.pow 2. (-.depth /. 1200.)) ~rel:3e-3

(* ---------- levels ---------- *)

let test_levels () =
  close "a note settles at CC7's default level" (steady_level 60) settled ~rel:5e-3;
  let with_cc ccn v =
    let gm = device () in
    cc gm ccn v;
    on gm 60;
    skip gm (seconds 0.05);
    Float.of_int (last (mono (render gm 1)))
  in
  close "CC7 at 64" (with_cc 7 64) (Float.of_int level *. Float.pow 10. (cc7_db 64 /. 20.) /. headroom) ~rel:5e-3;
  close "CC11 at 64 on top of CC7's 100" (with_cc 11 64) (settled *. Float.pow 10. (cc7_db 64 /. 20.)) ~rel:5e-3;
  (* velocity to attenuation, 8.4.1: the same concave curve *)
  close "velocity 64" (steady_level ~vel:64 60) (settled *. Float.pow 10. (cc7_db 64 /. 20.)) ~rel:5e-3;
  close "a preset's global attenuation adds 20 dB" (steady_level ~prog:5 60) (settled /. 10.) ~rel:5e-3;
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
  close "master volume at half" (Float.of_int (last (mono (render gm 1)))) (settled *. 8192. /. 16383.) ~rel:5e-3

(* ---------- envelopes and loops ---------- *)

let test_envelope () =
  (* attack 0.5 s straight in amplitude, decay 100 dB in 0.5 s to a
     20 dB sustain, release 100 dB in 0.5 s (8.1.2: 34-38) *)
  let gm = device () in
  program gm 3;
  on gm 60;
  let a = mono (render gm (seconds 1.0)) in
  let at s = Float.of_int a.(seconds s) in
  let attack_end = 0.5 +. 0.001 (* after the 1 ms default delay *) in
  close "half way up the attack" (at (attack_end /. 2.)) (settled /. 2.) ~rel:1e-2;
  close "10 dB into the decay" (at (attack_end +. 0.001 +. 0.05)) (settled *. Float.pow 10. (-0.5)) ~rel:2e-2;
  close "at the sustain level" (at 0.9) (settled /. 10.) ~rel:1e-2;
  off gm 60;
  let r = mono (render gm (seconds 0.1)) in
  close "20 dB into the release" (Float.of_int (last r)) (settled /. 100.) ~rel:5e-2;
  (* 76 dB more to the 96 dB end: 0.38 s after the note off *)
  skip gm (seconds 0.26);
  checki "sounding just before the end" (Midi_gm.sounding gm) 1;
  skip gm (seconds 0.04);
  checki "done after 96 dB" (Midi_gm.sounding gm) 0

let test_loops () =
  let sounding_after prog s =
    let gm = device () in
    program gm prog;
    on gm 60;
    skip gm (seconds s);
    Midi_gm.sounding gm
  in
  checki "a one-shot sample still plays at 0.09 s" (sounding_after 2 0.09) 1;
  checki "and stops at its end (0.1 s)" (sounding_after 2 0.11) 0;
  checki "a looped sample plays on" (sounding_after 0 1.0) 1;
  checki "an instrument's global zone gives the loop" (sounding_after 7 1.0) 1;
  checki "a preset cannot take the loop away" (sounding_after 6 1.0) 1;
  close "the loop keeps the level" (steady_level ~prog:0 60) settled ~rel:5e-3

(* ---------- notes, channels, voices ---------- *)

let sign_of ?(ch = 0) ?(vel = 127) ?(setup = fun _ -> ()) key =
  let gm = device () in
  setup gm;
  on gm ~ch ~vel key;
  skip gm (seconds 0.02);
  compare (last (mono (render gm 1))) 0

let test_channels () =
  checki "channel 10 plays bank 128" (sign_of ~ch:9 36) (-1);
  checki "channel 10 falls back to bank 128 program 0" (sign_of ~ch:9 ~setup:(fun gm -> program gm ~ch:9 40) 36) (-1);
  checki "a missing bank falls back to bank 0" (sign_of ~setup:(fun gm -> cc gm 0 3; program gm 0) 60) 1;
  (* CC0 = 8 takes effect at the program change: bank 8 program 1 is
     the constant, bank 0 program 1 the sine *)
  let gm = device () in
  cc gm 0 8;
  program gm 1;
  on gm 60;
  skip gm (seconds 0.02);
  let a = mono (render gm 200) in
  check "CC0 picks the bank" (Array.for_all (fun v -> v = a.(0)) a && a.(0) > 0);
  checki "key 59 plays the low zone" (sign_of ~setup:(fun gm -> program gm 7) 59) 1;
  checki "key 60 plays the high zone" (sign_of ~setup:(fun gm -> program gm 7) 60) (-1);
  checki "velocity 63 plays the soft zone" (sign_of ~vel:63 ~setup:(fun gm -> program gm 8) 60) 1;
  checki "velocity 64 plays the loud zone" (sign_of ~vel:64 ~setup:(fun gm -> program gm 8) 60) (-1)

let test_voices () =
  let gm = device () in
  on gm 60;
  on gm 60;
  skip gm 4;
  checki "the same key again: two voices while the first releases" (Midi_gm.sounding gm) 2;
  skip gm (seconds 0.01);
  checki "then one" (Midi_gm.sounding gm) 1;
  (* exclusive class 1: key 42 cuts key 46 within about a millisecond *)
  let gm = device () in
  on gm ~ch:9 46;
  on gm ~ch:9 36;
  skip gm (seconds 0.01);
  on gm ~ch:9 42;
  skip gm (seconds 0.005);
  checki "an exclusive class cuts the other note, not key 36" (Midi_gm.sounding gm) 2;
  (* the sustain pedal *)
  let gm = device () in
  cc gm 64 127;
  on gm 60;
  skip gm (seconds 0.01);
  off gm 60;
  skip gm (seconds 0.1);
  checki "a note held by the pedal sounds on" (Midi_gm.sounding gm) 1;
  close "at its level" (Float.of_int (last (mono (render gm 1)))) settled ~rel:5e-3;
  cc gm 64 0;
  skip gm (seconds 0.01);
  checki "the pedal up releases it" (Midi_gm.sounding gm) 0;
  (* all notes off releases, all sound off cuts *)
  let gm = device () in
  on gm 60;
  on gm 64;
  skip gm 32;
  cc gm 123 0;
  checki "all notes off leaves the releases sounding" (Midi_gm.sounding gm) 2;
  skip gm (seconds 0.01);
  checki "then they end" (Midi_gm.sounding gm) 0;
  let gm = device () in
  on gm 60;
  skip gm 32;
  cc gm 120 0;
  checki "all sound off is at once" (Midi_gm.sounding gm) 0;
  (* more notes than voices *)
  let gm = device () in
  for k = 0 to Midi_gm.voices + 9 do
    on gm (k mod 128)
  done;
  skip gm 32;
  checki "never more than the voices" (Midi_gm.sounding gm) Midi_gm.voices;
  (* GM System On, F0 7E dev 09 01 F7: power-on and silence *)
  let gm = device () in
  cc gm 7 0;
  on gm 60;
  skip gm 32;
  ev gm (P.Sysex "\x7E\x7F\x09\x01");
  checki "GM System On silences" (Midi_gm.sounding gm) 0;
  on gm 60;
  skip gm (seconds 0.05);
  close "and resets CC7" (Float.of_int (last (mono (render gm 1)))) settled ~rel:5e-3

(* ---------- the filter ---------- *)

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
  let open_ = level_of 1 96 and shut = level_of 4 96 in
  check (Printf.sprintf "far above the cutoff is 40 dB down (%.1f dB)" (20. *. Float.log10 (shut /. open_)))
    (shut < open_ /. 100.);
  let open_ = level_of 1 24 and shut = level_of 4 24 in
  close "two octaves below the cutoff passes" shut open_ ~rel:0.06

(* ---------- modulators ---------- *)

let test_modulators () =
  let module M = Midi_sf2_mod in
  let m ?(amount_source = 0) ?(transform = 0) source dest amount = { S.source; dest; amount; amount_source; transform } in
  let cc7 = 0x0587 in
  checki "seven defaults" (List.length M.defaults) 7;
  let ch = Midi_channel.create () in
  Midi_channel.control ch 7 0;
  let on_atten l = List.filter (fun x -> M.dest x = S.gen_attenuation) l in
  let total l = List.fold_left (fun a x -> a + M.value_q8 x ~velocity:127 ~key:60 ch) 0 (on_atten l) in
  (* CC7 at 0 is the curve's end: all of 960 cB *)
  checki "CC7 at 0 is 960 cB" (total M.defaults) (960 * 256);
  let silenced = M.instrument_list ~global:[ m cc7 S.gen_attenuation 0 ] ~local:[] in
  checki "an identical instrument modulator replaces the default" (List.length silenced) 7;
  checki "so CC7 does nothing" (total silenced) 0;
  let local_wins = M.instrument_list ~global:[ m cc7 S.gen_attenuation 0 ] ~local:[ m cc7 S.gen_attenuation 480 ] in
  checki "the local zone's replaces the global zone's" (total local_wins) (480 * 256);
  let added = M.preset_list M.defaults ~global:[] ~local:[ m cc7 S.gen_attenuation 480 ] in
  checki "a preset modulator adds to the instrument's" (total added) (1440 * 256);
  let other = M.preset_list M.defaults ~global:[] ~local:[ m 0x0587 S.gen_pan 100 ] in
  checki "one with another destination joins" (List.length other) 8;
  let dropped what x = check what (M.of_file x = None) in
  dropped "a link source is dropped" (m 127 S.gen_attenuation 10);
  dropped "a link destination is dropped" (m cc7 0x8001 10);
  dropped "CC6, data entry, is dropped" (m 0x0086 S.gen_attenuation 10);
  dropped "CC33, a low half, is dropped" (m 0x00A1 S.gen_attenuation 10);
  dropped "an unknown transform is dropped" (m ~transform:1 cc7 S.gen_attenuation 10);
  dropped "a destination past the generators is dropped" (m cc7 61 10);
  (* bipolar linear CC10 to pan, 8.4.6: -1 at 0, 0 at 64 *)
  let pan = List.find (fun x -> M.dest x = S.gen_pan) M.defaults in
  Midi_channel.control ch 10 0;
  checki "CC10 at 0 is pan -1000" (M.value_q8 pan ~velocity:127 ~key:60 ch) (-1000 * 256);
  Midi_channel.control ch 10 64;
  checki "CC10 at 64 is the middle" (M.value_q8 pan ~velocity:127 ~key:60 ch) 0;
  (* an absolute-value transform turns the negative half up *)
  let abs_pan = Option.get (M.of_file (m ~transform:2 0x028A S.gen_pan 1000)) in
  Midi_channel.control ch 10 0;
  checki "absolute value" (M.value_q8 abs_pan ~velocity:127 ~key:60 ch) (1000 * 256)

(* ---------- a bank at the ends of every range ---------- *)

(* Every generator a zone may hold at its largest or smallest 16-bit
   value, in the instrument and again in the preset: the voice must
   neither raise nor stop the device (8.1.3 asks for the nearest legal
   value). The sample offsets are left out so the voices still sound;
   at these values they would only place the sample at an end of smpl. *)
let test_extremes () =
  let offsets =
    [ S.gen_start_offset; S.gen_end_offset; S.gen_loop_start_offset; S.gen_loop_end_offset; S.gen_start_coarse;
      S.gen_end_coarse; S.gen_loop_start_coarse; S.gen_loop_end_coarse ]
  in
  let structural g =
    g = S.gen_instrument || g = S.gen_sample_id || g = S.gen_key_range || g = S.gen_vel_range || List.mem g offsets
  in
  List.iter
    (fun v ->
      let gens = List.filter_map (fun g -> if structural g then None else Some (g, v)) (List.init S.gen_count Fun.id) in
      let file =
        B.build samples
          [ { B.i_global = None; i_zones = [ zone ~gens 1 ] } ]
          [ { B.bank = 0; program = 0; p_global = None; p_zones = [ zone ~gens 0 ] } ]
      in
      match S.parse file with
      | Error e -> check ("the extreme bank parses: " ^ e) false
      | Ok b ->
        let gm = Midi_gm.create ~rate b in
        let name = Printf.sprintf "generators at %d" v in
        match
          for k = 0 to 127 do
            on gm k ~vel:(1 + (k mod 127))
          done;
          check (name ^ ": voices sound") (Midi_gm.sounding gm > 0);
          cc gm 1 127;
          bend gm 16383;
          skip gm (seconds 0.05);
          for k = 0 to 127 do
            off gm k
          done;
          skip gm (seconds 0.05)
        with
        | () -> ()
        | exception e -> check (name ^ ": " ^ Printexc.to_string e) false)
    [ 32767; -32768 ]

(* ---------- through the bytes, and the same every time ---------- *)

let script =
  (* time in samples, bytes *)
  [ (0, [ 0xC0; 4; 0xC1; 3; 0xB0; 1; 64 ]);
    (0, [ 0x90; 72; 127; 0x91; 60; 100; 0xB1; 10; 30 ]);
    (2000, [ 0x99; 36; 110; 46; 90 ]);
    (4000, [ 0xE0; 0; 0x50; 0x99; 42; 100 ]);
    (12000, [ 0x80; 72; 0; 0xB0; 64; 127; 0x90; 67; 90 ]);
    (20000, [ 0x81; 60; 0; 0x80; 67; 0; 0xB0; 64; 0 ]) ]

let run_script () =
  let s = Midi_synth.create ~rate (Midi_synth.General_midi bank) in
  let out = Array.make (2 * seconds 0.6) 0 in
  let todo = ref script in
  for i = 0 to (Array.length out / 2) - 1 do
    let rec due () =
      match !todo with
      | (t, bytes) :: rest when t <= i ->
        List.iter (Midi_synth.byte s) bytes;
        todo := rest;
        due ()
      | _ :: _ | [] -> ()
    in
    due ();
    Midi_synth.sample s;
    out.(2 * i) <- Midi_synth.left s;
    out.((2 * i) + 1) <- Midi_synth.right s
  done;
  out

(* FNV-1a over the samples' 16-bit values, kept to 48 bits *)
let digest a =
  let mask = 0xFFFF_FFFF_FFFF in
  Array.fold_left (fun h v -> ((h lxor (v land 0xFFFF)) * 0x100_0000_01b3) land mask) 0x9ce4_8422_2325 a

let test_bytes () =
  let a = run_script () and b = run_script () in
  check "the same bytes make the same samples" (a = b);
  check "something sounds" (Array.exists (fun v -> v <> 0) a);
  let d = digest a in
  (* The samples of this script, as an arm64 host made them. Synthesis
     is integer arithmetic only (RFC 0009), so an amd64 host must make
     the same: a change here is a change in the sound. *)
  checki "the script's samples" d 258456031479203;
  let s = Midi_synth.create ~rate (Midi_synth.General_midi bank) in
  List.iter (Midi_synth.byte s) [ 0xC0; 1; 0x90; 60; 127 ];
  let a = Array.init (seconds 0.3) (fun _ -> Midi_synth.sample s; Midi_synth.mono s) in
  close "bytes reach the device" (frequency (Array.sub a (seconds 0.02) (seconds 0.25))) sine_hz ~rel:1e-4

let () =
  test_parse ();
  test_pitch ();
  test_levels ();
  test_envelope ();
  test_loops ();
  test_channels ();
  test_voices ();
  test_filter ();
  test_modulators ();
  test_extremes ();
  test_bytes ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end;
  print_endline "MIDI GM (SoundFont 2): all passed"
