(* The TVP of one partial, measured from the pitch it gives the wave
   generator. *)

open Mt32_fixture
module Tvp = Midi_mt32_tvp
module B = Mt32_timbre_builder
module R = Midi_mt32_rom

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
  near_rel "halfway up" (Float.of_int (half - square)) (Float.of_int (top - square) /. 2.) 0.01;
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
   | b :: a :: _ -> near_rel "LFO: period" (Float.of_int (b - a)) (2. *. big_ticks 41 *. per_big_tick) 0.02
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


(* the sample at which the pitch first equals [want] *)
let reaches ?limit t n want = calls_until ?limit (fun () -> ignore (Tvp.next t n); Tvp.pitch t) (( = ) want)

(* What the review found untested: the time keyfollow, the delta and
   duration limits, the device's stepped line, the LFO at note-off, the
   update a line ends on, the master tune on PCM, the fine tune's
   rounding *)
let test_tvp_more () =
  let up = (50 * 21845) asr 6 in
  let glide = [ (B.penv_depth, 10); (B.penv_level 1, 100); (B.penv_level 2, 100); (B.penv_level 3, 100) ] in
  (* T1 50 less 6 at key 72 *)
  let time ~key =
    let n = B.note ~key ((B.penv_time 0, 50) :: (B.penv_time_keyfollow, 4) :: glide) in
    reaches (tvp n) n (Tvp.base_pitch n + up)
  in
  near_rel "key 72 takes 6 off T1" (Float.of_int (time ~key:72)) (big_ticks 44 *. per_big_tick) 0.02;
  near_rel "key 60 keeps T1" (Float.of_int (time ~key:60)) (big_ticks 50 *. per_big_tick) 0.02;
  (* L0 0 to L1 100 at depth 10 is 34133 wide: the line starts 32767
     below L1 *)
  let n = B.note ((B.penv_level 0, 0) :: (B.penv_time 0, 50) :: glide) in
  let t = tvp n in
  let second = run t n 9 - square in
  check "a change past 32767 starts 32767 away" (second > up - 32767 - 64 && second <= up - 32767 + 64);
  (* key 12 at time keyfollow 4 stretches T1 100 to 124: span 44194 x
     2^15 / 4096 big ticks, cut to 32767, ended on the update past it *)
  let n = B.note ~key:12 ((B.penv_time 0, 100) :: (B.penv_time_keyfollow, 4) :: glide) in
  checki "duration at most 32767 big ticks"
    (reaches ~limit:600_000 (tvp n) n (Tvp.base_pitch n + up))
    ((8 * (((32767 * 256) + 124) / 125)) + 1);
  (* the device's line: a change of 7 over duration 17 keeps 15 bits of
     27569 / 2^17 a big tick and drops the low 4 bits of the 33 big
     ticks to go, so its first step lands 4 below the start *)
  let n = B.note [ (B.penv_level 1, 72); (B.penv_time 0, 17) ] in
  checki "a stepped line" (run (tvp n) n 9) (square - 4);
  (* note-off stops the LFO: L4 exactly *)
  let n = B.note [ (B.lfo_depth, 50); (B.lfo_rate, 90); (B.penv_time 3, 1) ] in
  let t = tvp n in
  ignore (run t n 3000);
  Tvp.start_decay t;
  checki "note-off: no LFO left" (run t n 400) square;
  (* the rate keeps its low bits rounded down: 26 over duration 1 is
     25600 / 2^13 a big tick, 8 big ticks to go, a first step to 1 *)
  let n = B.note [ (B.penv_depth, 1); (B.penv_level 1, 90); (B.penv_time 0, 1) ] in
  checki "the rate rounds down" (run (tvp n) n 9) (square + 1);
  (* T1 and T2 1: 8 big ticks each. L1 ends on update 17 (17 x 125 /
     256 = 8), when L2's line starts; L2 is reached on update 33, as
     T3 begins *)
  let n =
    B.note
      [ (B.penv_depth, 10); (B.penv_level 1, 100); (B.penv_level 2, 0); (B.penv_time 0, 1); (B.penv_time 1, 1); (B.penv_time 2, 50) ]
  in
  checki "a line ends on the update that reaches its big tick" (reaches (tvp n) n (square - up - 1)) ((8 * 33) + 1);
  (* a PCM wave without the tune bit takes the master tune *)
  let rom = Mt32_rom_builder.rom () in
  let w = R.wave rom 0 in
  check "fixture: wave 0 takes the tune" (not w.tune_fixed);
  let system = B.system () in
  system.master_tune <- 100;
  let n = B.note ~system ~pcm:w [] in
  checki "PCM: master tune" (run (tvp n) n 1) (Tvp.base_pitch n + 100);
  (* cents round towards 0, as the device's division does *)
  checki "fine -50 cents" (Tvp.base_pitch (B.note [ (B.fine, 0) ])) (square - 170)

let run () =
  test_tvp ();
  test_tvp_more ()
