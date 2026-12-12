(* The LA32 model: its tables, its ramps and one wave generator, measured
   from the samples it makes. *)

open Mt32_fixture
module T = Midi_mt32_tables
module Ramp = Midi_mt32_ramp
module W = Midi_mt32_wave
module R = Midi_mt32_rom
module B = Mt32_rom_builder

let near name got want tolerance =
  if Float.abs (got -. want) > tolerance then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %g want %g (+-%g)\n%!" name got want tolerance
  end

let test_tables () =
  check "margin" (T.rounding_margin () > 1e-6);
  checki "gain 0" (T.gain_q30 0) Midi_tables.q30;
  checki "gain an octave" (T.gain_q30 T.octave) (Midi_tables.q30 / 2);
  checki "gain at silence" (T.gain_q30 T.silence) 0;
  check "gain just above silence" (T.gain_q30 (T.silence - 1) > 0);
  check "gain negative" (try ignore (T.gain_q30 (-1)); false with Invalid_argument _ -> true);
  near "gain 170/4096 octave" (Float.of_int (T.gain_q30 170) /. Float.of_int Midi_tables.q30) (2. ** (-170. /. 4096.)) 1e-9;
  (* 2^((n + 24) / 8) from 2^(k/8) in 12 fraction bits, plus 1/8,
     rounded down: under the formula by up to 1/8 at the slow end.
     Speeds 14, 17 and 50 are the ones the added 1/8 carries up. *)
  checkl "ramp steps"
    (List.map T.ramp_step [ 0; 1; 2; 7; 8; 11; 13; 14; 16; 17; 50; 64; 127 ])
    [ 8; 8; 9; 14; 16; 20; 24; 27; 32; 35; 609; 2048; 480768 ];
  check "ramp steps never fall" (List.for_all (fun n -> T.ramp_step n >= T.ramp_step (n - 1)) (List.init 127 succ));
  checkl "time log" (List.map T.time_log [ 0; 1; 2; 3; 4; 255 ]) [ 64; 64; 72; 77; 80; 128 ];
  checkl "level cut" (List.map T.level_cut [ 0; 1; 9; 99; 100 ]) [ 255; 218; 129; 1; 0 ];
  checkl "master cut" (List.map T.master_cut [ 0; 1; 2; 64; 100 ]) [ 255; 106; 90; 10; 0 ];
  checkl "pulse width" (List.map T.pulse_width [ 0; 10; 50; 100 ]) [ 0; 26; 128; 255 ];
  checkl "key pitch" (List.map T.key_pitch [ 60; 61; 62; 72; 59; 48 ]) [ 0; 341; 683; 4096; -341; -4096 ];
  checkl "pan" (List.map T.pan_factor [ 0; 1; 4; 7; 14 ]) [ 0; 585; 2341; 4096; 8192 ];
  (* the device's tables, at their documented anchors *)
  checkl "bias amp ends" [ T.bias_amp 0; T.bias_amp 12 ] [ 255; 0 ];
  checkl "keyfollow 1" [ T.pitch_keyfollow 11; T.cutoff_keyfollow 11 ] [ 8192; 21 ];
  checkl "keyfollow 0" [ T.pitch_keyfollow 3; T.cutoff_keyfollow 3 ] [ 0; 0 ];
  checkl "bias cutoff middle" [ T.bias_cutoff 7 ] [ 0 ];
  for i = 1 to 7 do
    near
      (Printf.sprintf "divisor %d" i)
      (Float.of_int (T.pitch_divisor i) /. Float.of_int (T.pitch_divisor (i - 1)))
      (2. ** (1. /. 8.))
      1e-3
  done;
  checkl "pan pair" (List.map (fun p -> T.pan_master p + T.pan_slave p) [ 0; 7; 14 ]) [ 0; 7; 14 ]

(* samples until [r] reaches its target, with the interrupt's delay *)
let run_ramp r =
  let rec go n =
    let v = Ramp.next r in
    if Ramp.interrupt r then (n, v) else if n > 10_000_000 then (n, -1) else go (n + 1)
  in
  go 1

let level n = n lsl Ramp.fraction_bits

let test_ramp () =
  let r = Ramp.create () in
  Ramp.start r ~target:100 ~increment:0;
  for _ = 1 to 1000 do
    ignore (Ramp.next r)
  done;
  check "increment 0 holds, raises nothing" (Ramp.next r = 0 && not (Ramp.interrupt r));
  (* up at speed 64: 2^11 a sample, so 100 levels in 100 x 128 samples *)
  Ramp.start r ~target:100 ~increment:64;
  let samples, value = run_ramp r in
  checki "up: samples to the interrupt" samples ((100 * 128) + 7);
  checki "up: at the target" value (level 100);
  (* still running: the next interrupt one delay and one sample later *)
  let again, _ = run_ramp r in
  checki "a running ramp raises again" again (Ramp.interrupt_delay + 1);
  (* down is one unit a sample faster *)
  Ramp.start r ~target:0 ~increment:(0x80 lor 0);
  let samples, value = run_ramp r in
  checki "down: samples" samples (((level 100 + 8) / 9) + Ramp.interrupt_delay);
  checki "down: at 0" value 0;
  (* a value past the target in the ramp's direction jumps to it *)
  Ramp.start r ~target:50 ~increment:(0x80 lor 1);
  ignore (run_ramp r);
  Ramp.start r ~target:30 ~increment:1;
  checki "past the target: set at once" (Ramp.next r) (level 30);
  Ramp.reset r;
  checki "reset" (Ramp.next r) 0;
  let refused f = try f (); false with Invalid_argument _ -> true in
  check "target past a byte" (refused (fun () -> Ramp.start r ~target:256 ~increment:1));
  check "increment past a byte" (refused (fun () -> Ramp.start r ~target:1 ~increment:256));
  check "negative target" (refused (fun () -> Ramp.start r ~target:(-1) ~increment:1));
  check "negative increment" (refused (fun () -> Ramp.start r ~target:1 ~increment:(-1)));
  (* a speed of time_log d - t crosses d levels in about 2^(7 + t/8)
     samples, whatever d *)
  List.iter
    (fun (d, t) ->
      Ramp.reset r;
      Ramp.start r ~target:d ~increment:(T.time_log d - t);
      let samples, _ = run_ramp r in
      let expected = 2. ** (7. +. (Float.of_int t /. 8.)) in
      let ratio = Float.of_int (samples - Ramp.interrupt_delay) /. expected in
      check (Printf.sprintf "time %d over %d levels: ratio %.3f" t d ratio) (ratio > 0.9 && ratio < 1.01))
    [ (1, 20); (2, 30); (37, 30); (100, 40); (255, 50); (155, 60) ]

let collect w n = Array.init n (fun _ -> W.next w)

(* The frequency from the samples between the first and the last rising
   zero crossing, at 32000 Hz. *)
let frequency s =
  let crossings = ref [] in
  for i = 1 to Array.length s - 1 do
    if s.(i - 1) < 0 && s.(i) >= 0 then crossings := i :: !crossings
  done;
  match (!crossings, List.rev !crossings) with
  | last :: _, first :: _ when last > first ->
    Float.of_int (List.length !crossings - 1) *. Float.of_int W.sample_rate /. Float.of_int (last - first)
  | _ -> 0.

let cutoff c = c lsl Ramp.fraction_bits
let middle_c = 261.6256

let synth ?(sawtooth = false) ?(pulse_width = 0) ?(resonance = 1) ~pitch ~cut () =
  let w = W.create () in
  W.start_synth w ~sawtooth ~pulse_width ~resonance;
  W.set_pitch w pitch;
  W.set_cutoff w (cutoff cut);
  w

let peak s = Array.fold_left (fun m v -> max m (abs v)) 0 s

let test_synth () =
  let s = collect (synth ~pitch:W.square_pitch ~cut:W.cutoff_max ()) 32000 in
  near "square at middle C" (frequency s) middle_c 0.05;
  let s = collect (synth ~pitch:(W.square_pitch + T.octave) ~cut:W.cutoff_max ()) 32000 in
  near "an octave up" (frequency s) (2. *. middle_c) 0.1;
  let s = collect (synth ~sawtooth:true ~pitch:W.square_pitch ~cut:W.cutoff_max ()) 32000 in
  near "sawtooth: an octave up" (frequency s) (2. *. middle_c) 0.1;
  (* at the middle cutoff the wave is a sine at full level *)
  let w = synth ~pitch:W.square_pitch ~cut:W.cutoff_middle () in
  let s = collect w 4000 in
  let step = 2. ** ((Float.of_int W.square_pitch /. 4096.) -. 16.) in
  let worst = ref 0 in
  Array.iteri
    (fun n v ->
      let want = Float.to_int (Float.round (8191. *. Float.sin (2. *. Float.pi *. step *. Float.of_int n))) in
      worst := max !worst (abs (v - want)))
    s;
  check (Printf.sprintf "middle cutoff: a sine (worst %d)" !worst) (!worst <= 2);
  (* each level below the middle lowers it by 1/8 octave *)
  let s = collect (synth ~pitch:W.square_pitch ~cut:(W.cutoff_middle - 16) ()) 4000 in
  near "16 levels below: 2 octaves down" (Float.of_int (peak s)) 2047.75 2.;
  (* attenuation: an octave halves *)
  let w = synth ~pitch:W.square_pitch ~cut:W.cutoff_middle () in
  W.set_attenuation w T.octave;
  near "attenuation an octave" (Float.of_int (peak (collect w 4000))) 4095.5 2.;
  W.set_attenuation w max_int;
  check "past silence: 0" (Array.for_all (( = ) 0) (collect w 1000));
  (* at the top cutoff the four quarter sines together are 1/128 of the
     period: a square wave, high half the time, its flat top at 8191
     where the chip's exponent table ends *)
  let s = collect (synth ~pitch:W.square_pitch ~cut:W.cutoff_max ()) 32000 in
  let tops = Array.fold_left (fun n v -> if v = 8191 then n + 1 else n) 0 s in
  check (Printf.sprintf "top cutoff: flat top at 8191 (%d samples)" tops) (tops > 10000);
  checki "a full sample keeps its sign through the ring" (W.ring 8191 8191) 8190;
  let flat = Array.fold_left (fun n v -> if abs v >= 8100 then n + 1 else n) 0 s in
  check (Printf.sprintf "top cutoff: flat %d of 32000" flat) (flat > 31000);
  let high s = Float.of_int (Array.fold_left (fun n v -> if v > 0 then n + 1 else n) 0 s) /. 32000. in
  near "duty at pulse width 0" (high s) 0.5 0.01;
  (* pulse width 255 shortens the high stretch by 127 x 64 / 4096 octave *)
  let s = collect (synth ~pulse_width:255 ~pitch:W.square_pitch ~cut:W.cutoff_max ()) 32000 in
  near "duty at pulse width 255" (high s) (0.5 *. (2. ** (-127. *. 64. /. 4096.))) 0.01;
  (* resonance: a sine at the cutoff's frequency. Cutoff 176 stretches
     the quarter sines 8 times: four of its periods in each half of a
     50 Hz wave. The difference between resonance 31 and 1 is it. *)
  let pitch = W.square_pitch + Float.to_int (Float.round (4096. *. Float.log2 (50. /. middle_c))) in
  let quiet = collect (synth ~resonance:1 ~pitch ~cut:176 ()) 640 in
  let loud = collect (synth ~resonance:31 ~pitch ~cut:176 ()) 640 in
  let d = Array.mapi (fun i v -> v - quiet.(i)) loud in
  let rising = ref 0 in
  for i = 1 to 319 do
    if d.(i - 1) < 0 && d.(i) >= 0 then incr rising
  done;
  checki "resonance periods in half a wave" !rising 3;
  check "resonance is loud" (peak d > 4000);
  (* below the middle it is far down *)
  let quiet = collect (synth ~resonance:1 ~pitch ~cut:100 ()) 640 in
  let loud = collect (synth ~resonance:31 ~pitch ~cut:100 ()) 640 in
  check "resonance below the middle" (peak (Array.mapi (fun i v -> v - quiet.(i)) loud) < 100);
  check "pulse width range" (try W.start_synth (W.create ()) ~sawtooth:false ~pulse_width:256 ~resonance:1; false with Invalid_argument _ -> true);
  check "resonance range" (try W.start_synth (W.create ()) ~sawtooth:false ~pulse_width:0 ~resonance:32; false with Invalid_argument _ -> true)

(* A PCM sample from its code: a sign and 2^((m - 32787) / 2048) of
   8191, rounded down *)
let decode ?(attenuation = 0) code =
  let m = code land 0x7FFF in
  let size =
    Float.to_int
      (Float.floor (8191. *. (2. ** (-.Float.of_int ((2 * (32787 - m)) + attenuation) /. 4096.))))
  in
  if code land 0x8000 <> 0 then -size else size

let pcm_reader rom (wave : R.wave) ~pitch ~interpolated =
  let w = W.create () in
  W.start_pcm w rom wave ~interpolated;
  W.set_pitch w pitch;
  w

let own_rate = 20480

let test_pcm () =
  let rom = B.rom () in
  let looped = R.wave rom 1 and once = R.wave rom 0 in
  check "fixtures: looped and not" (looped.looped && not once.looped);
  (* at its own rate the wave plays word after word *)
  let w = pcm_reader rom looped ~pitch:own_rate ~interpolated:true in
  let s = collect w (looped.length + 100) in
  let worst = ref 0 in
  for n = 0 to looped.length - 1 do
    worst := max !worst (abs (s.(n) - decode (R.pcm_word rom (looped.address + n))))
  done;
  check (Printf.sprintf "own rate: word after word (worst %d)" !worst) (!worst <= 1);
  check "looped: starts again" (Array.sub s looped.length 100 = Array.sub s 0 100);
  (* across the loop, at a step that does not divide the length: the
     position keeps its fraction and the last word leads to the first.
     The step is the documented 2^(p/4096 - 5) at Midi_tables' precision.
     Words of every size, so that the first word of the wave is heard. *)
  let rom = B.rom_with_codes (fun i -> (i * 40503) land 0xFFFF) in
  checki "codes round trip" (R.pcm_word rom 12345) ((12345 * 40503) land 0xFFFF);
  let pitch = own_rate + 1000 in
  let step = Midi_tables.ratio_q32 ~cents_q8:(75 * (pitch - 65536)) asr 5 in
  let w = pcm_reader rom looped ~pitch ~interpolated:true in
  let n = (2 * looped.length) in
  let s = collect w n in
  let d i = decode (R.pcm_word rom (looped.address + (i mod looped.length))) in
  let wrong = ref 0 in
  for k = 0 to n - 1 do
    let p = k * step mod (looped.length lsl 16) in
    let i = p lsr 16 in
    let want = d i + (((d (i + 1) - d i) * (p land 0xFFFF)) asr 16) in
    if abs (s.(k) - want) > 1 then incr wrong
  done;
  checki "across the loop" !wrong 0;
  (* a wave that does not loop: the step past its end is already 0 *)
  let loud = B.rom_with_codes (fun _ -> 0x7FFF) in
  let w = pcm_reader loud once ~pitch:own_rate ~interpolated:true in
  let s = collect w once.length in
  checkl "not looped: the last two samples" [ s.(once.length - 2); s.(once.length - 1) ] [ decode 0x7FFF; 0 ];
  check "not looped: ends" ((not (W.active w)) && W.next w = 0);
  let wide = B.wide_rom () in
  let last = R.wave wide (R.waves wide - 1) in
  check "a wave of a larger ROM"
    (last.address + last.length > R.pcm_words loud
    && try W.start_pcm (W.create ()) loud last ~interpolated:true; false with Invalid_argument _ -> true);
  let rom = B.rom () in
  (* an octave up reads every other word *)
  let w = pcm_reader rom looped ~pitch:(own_rate + T.octave) ~interpolated:true in
  let s = collect w 100 in
  check "octave up" (List.for_all (fun n -> abs (s.(n) - decode (R.pcm_word rom (looped.address + (2 * n)))) <= 1) (List.init 100 Fun.id));
  (* an octave down: every other sample lies halfway, unless held *)
  let w = pcm_reader rom looped ~pitch:(own_rate - T.octave) ~interpolated:true in
  let s = collect w 200 in
  let half n = (s.(n) + s.(n + 2)) / 2 in
  check "octave down, interpolated" (List.for_all (fun n -> abs (s.((2 * n) + 1) - half (2 * n)) <= 2) (List.init 99 Fun.id));
  let w = pcm_reader rom looped ~pitch:(own_rate - T.octave) ~interpolated:false in
  let s = collect w 200 in
  check "octave down, held" (List.for_all (fun n -> s.((2 * n) + 1) = s.(2 * n)) (List.init 99 Fun.id));
  (* attenuation adds to the code's logarithm *)
  let w = pcm_reader rom looped ~pitch:own_rate ~interpolated:true in
  W.set_attenuation w 1000;
  let s = collect w 500 in
  check "attenuation"
    (List.for_all (fun n -> abs (s.(n) - decode ~attenuation:1000 (R.pcm_word rom (looped.address + n))) <= 1) (List.init 500 Fun.id));
  (* the master tune bit of the length byte *)
  let edited =
    B.control ~edit:(fun b -> Bytes.set_uint8 b (B.map.pcm_table + 5) (Bytes.get_uint8 b (B.map.pcm_table + 5) lor 1)) ()
  in
  let pcm = Lazy.force B.the_pcm in
  match R.load ~known:(B.known_of ~control:edited ~pcm ()) ~control:edited ~pcm with
  | Error e -> check ("tune bit ROM: " ^ R.error_message e) false
  | Ok t -> checkl "tune fixed" [ Bool.to_int (R.wave t 0).tune_fixed; Bool.to_int (R.wave t 1).tune_fixed ] [ 0; 1 ]

let test_ring () =
  checkl "ring" [ W.ring 8191 8191; W.ring 4096 (-4096); W.ring 0 5000; W.ring (-8192) 8191 ] [ 8190; -2048; 0; -8191 ];
  (* past 14 bits a sample wraps to the other sign *)
  checkl "ring wraps" [ W.ring 8192 8191; W.ring 16384 4096; W.ring (-8193) 8192 ] [ -8191; 0; -8191 ]

(* the samples of one fixed run, hashed: the same on every host *)
let test_digest () =
  let w = synth ~sawtooth:true ~pulse_width:200 ~resonance:25 ~pitch:30000 ~cut:150 () in
  let b = Buffer.create 65536 in
  for n = 0 to 16383 do
    if n mod 512 = 0 then begin
      W.set_cutoff w (cutoff (130 + (n / 512 * 3)));
      W.set_attenuation w (n / 8)
    end;
    Buffer.add_string b (string_of_int (W.next w));
    Buffer.add_char b ' '
  done;
  checks "synth digest" (Digest.to_hex (Digest.string (Buffer.contents b))) "c17daf7c3918fd77a66687764f3592cd"

let run () =
  test_tables ();
  test_ramp ();
  test_synth ();
  Mt32_wave_reference.run ();
  test_pcm ();
  test_ring ();
  test_digest ()
