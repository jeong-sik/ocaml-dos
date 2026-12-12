(* A timbre read from its bytes, and the TVP of one partial measured
   from the pitch it gives the wave generator. *)

open Mt32_fixture
module P = Midi_mt32_timbre
module Tvp = Midi_mt32_tvp
module B = Mt32_timbre_builder
module R = Midi_mt32_rom

let near name got want tolerance =
  if Float.abs (got -. want) > tolerance *. Float.abs want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %g want %g (+-%g%%)\n%!" name got want (tolerance *. 100.)
  end

let test_timbre () =
  let fields = [ (B.coarse, 200); (B.resonance, 255); (B.tva_time 4, 77); (B.penv_level 4, 99); (B.lfo_modulation, 33) ] in
  let t = P.parse ("xx" ^ B.bytes ~structure:1 ~plays:0x05 ~sustains:false fields) 2 in
  let p = t.partials.(3) in
  checks "name" t.name "TEST TONE ";
  checkl "fields at their offsets"
    [ p.wg.coarse; p.tvf.resonance; p.tva.tva_times.(4); p.pitch_env.levels.(4); p.pitch_lfo.modulation ]
    [ 96; 30; 77; 99; 33 ];
  checkl "plays partials 1 and 3" (Array.to_list (Array.map Bool.to_int t.plays)) [ 1; 0; 1; 0 ];
  check "no sustain" (not t.sustains);
  check "structure 2: ring and the first" ((fst t.pairs).mix = P.Ring_and_first);
  let pcm_firsts = List.map (fun i -> Bool.to_int (P.structure i).first_pcm) (List.init 13 Fun.id) in
  checkl "structures with a PCM first partial" pcm_firsts [ 0; 0; 1; 1; 0; 1; 1; 0; 1; 0; 1; 0; 1 ];
  check "a structure past 12" (P.structure 200 = P.structure 12);
  check "too short" (try ignore (P.parse (String.make 245 'a') 0); false with Invalid_argument _ -> true)

let tvp n =
  let t = Tvp.create () in
  Tvp.reset t n;
  t

(* the pitch after [k] samples *)
let run t n k =
  for _ = 1 to k do
    ignore (Tvp.next t n)
  done;
  Tvp.pitch t

let square = Midi_mt32_wave.square_pitch

(* samples a big tick lasts: 256 ticks of 125 per 8 samples *)
let per_big_tick = 256. *. 8. /. 125.

(* big ticks of a duration 1-127 *)
let big_ticks d =
  let d = d - 1 in
  Float.of_int (Midi_mt32_tables.pitch_divisor (d land 7)) *. (2. ** Float.of_int (d lsr 3)) /. 4096.

let test_tvp () =
  let base ?(key = 60) ?pcm ?(fine_tune = 50) fields = Tvp.base_pitch (B.note ~key ?pcm ~fine_tune fields) in
  checki "middle C" (base []) square;
  checki "an octave up" (base ~key:72 []) (square + 4096);
  checki "sawtooth" (base [ (B.waveform, 1) ]) 33037;
  checki "coarse +12" (base [ (B.coarse, 48) ]) (square + 4096);
  checki "fine +50 cents" (base [ (B.fine, 100) ]) (square + (50 * 4096 / 1200));
  checki "patch fine -50 cents" (base ~fine_tune:0 []) (square - (50 * 4096 / 1200));
  checki "keyfollow 0" (base ~key:72 [ (B.pitch_keyfollow, 3) ]) square;
  checki "keyfollow 1/2" (base ~key:72 [ (B.pitch_keyfollow, 7) ]) (square + 2048);
  (* with every time 0 the first update is at L3: velocity 63 at
     sensitivity 3 takes half the depth *)
  let levels = [ (B.penv_depth, 10); (B.penv_level 1, 100); (B.penv_level 2, 100); (B.penv_level 3, 100) ] in
  let at_l3 ?(velocity = 64) fields =
    let n = B.note ~velocity (levels @ fields) in
    run (tvp n) n 1 - square
  in
  checki "L3 at once" (at_l3 []) ((50 * 21845) asr 6);
  checki "velocity 63, sensitivity 3" (at_l3 ~velocity:63 [ (B.penv_velocity, 3) ]) ((50 * (((32768 - (64 lsl 8)) * 21845) asr 15)) asr 6);
  checki "sensitivity past 3 reads as 3" (at_l3 ~velocity:63 [ (B.penv_velocity, 9) ]) (at_l3 ~velocity:63 [ (B.penv_velocity, 3) ]);
  let rom = Mt32_rom_builder.rom () in
  let w = R.wave rom 0 in
  checki "a PCM wave's own pitch" (base ~pcm:w []) (max 0 (min Midi_mt32_wave.pitch_max w.pitch));
  (* the processor updates every 8 samples *)
  let n = B.note [] in
  let t = tvp n in
  let updates = List.filter (fun _ -> Tvp.next t n) (List.init 40 Fun.id) in
  checki "updates in 40 samples" (List.length updates) 5;
  (* depth 10: L 100 is 50 semitones up; T1 50 in a straight line *)
  let glide = [ (B.penv_depth, 10); (B.penv_time 0, 50); (B.penv_level 1, 100); (B.penv_level 2, 100); (B.penv_level 3, 100) ] in
  let n = B.note glide in
  let t = tvp n in
  let top = square + (50 * 21845 / 64) in
  let total = big_ticks 50 *. per_big_tick in
  let half = run t n (Float.to_int (total /. 2.)) in
  near "halfway up" (Float.of_int (half - square)) (Float.of_int (top - square) /. 2.) 0.01;
  ignore (run t n (Float.to_int (total /. 2.) + 100));
  checki "at L1" (Tvp.pitch t) top;
  (* the LFO: a triangle 2 x (depth + modulation x sensitivity / 128)
     each side, half a period over duration 101 - rate *)
  let part = B.part () in
  part.modulation <- 127;
  let n = B.note ~part [ (B.lfo_rate, 60); (B.lfo_depth, 50); (B.lfo_modulation, 100) ] in
  let t = tvp n in
  let swing = 2 * (50 + (127 * 100 / 128)) in
  let s = Array.init 40000 (fun _ -> run t n 1) in
  let tail = Array.sub s 10000 30000 in
  checki "LFO: highest" (Array.fold_left max min_int tail) (square + swing);
  checki "LFO: lowest" (Array.fold_left min max_int tail) (square - swing);
  let peaks = ref [] in
  Array.iteri (fun i v -> if v = square + swing && (i = 0 || tail.(i - 1) <> v) then peaks := i :: !peaks) tail;
  (match !peaks with
   | b :: a :: _ -> near "LFO: period" (Float.of_int (b - a)) (2. *. big_ticks 41 *. per_big_tick) 0.02
   | _ -> check "LFO: two peaks" false);
  (* note-off: to L4 in T4 *)
  let n = B.note [ (B.penv_depth, 10); (B.penv_time 3, 1); (B.penv_level 4, 0) ] in
  let t = tvp n in
  ignore (run t n 100);
  Tvp.start_decay t;
  checki "note-off: to L4, rounded down" (run t n 400) (square + ((-50 * 21845) asr 6));
  (* bend and master tune add; a wave with its tune bit set keeps out of
     the master tune *)
  let part = B.part () and system = B.system () in
  part.bend <- 4096;
  system.master_tune <- 100;
  let n = B.note ~part ~system [] in
  checki "bend and tune" (run (tvp n) n 1) (square + 4096 + 100);
  let n = B.note ~part ~system [ (B.bender, 0) ] in
  checki "bender off" (run (tvp n) n 1) (square + 100);
  let control = Mt32_rom_builder.control ~edit:(fun b ->
        let at = Mt32_rom_builder.map.pcm_table + 1 in
        Bytes.set_uint8 b at (Bytes.get_uint8 b at lor 1)) () in
  let pcm = Lazy.force Mt32_rom_builder.the_pcm in
  match R.load ~known:(Mt32_rom_builder.known_of ~control ~pcm ()) ~control ~pcm with
  | Error e -> check ("tune bit ROM: " ^ R.error_message e) false
  | Ok rom ->
    let w = R.wave rom 0 in
    check "fixture: wave 0 keeps out of the tune" w.tune_fixed;
    let n = B.note ~part ~system ~pcm:w [] in
    checki "PCM: no master tune" (run (tvp n) n 1) (Tvp.base_pitch n + 4096)

let run () =
  test_timbre ();
  test_tvp ()
