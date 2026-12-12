(* The TVF of one partial, measured from the cutoff it gives the wave
   generator sample by sample. *)

open Mt32_fixture
module Tvf = Midi_mt32_tvf
module B = Mt32_timbre_builder

let cutoff_level v = v lsr Midi_mt32_ramp.fraction_bits

let test_tvf () =
  let base fields ~base_pitch =
    let n = B.note fields in
    let t = Tvf.create () in
    Tvf.reset t n ~base_pitch;
    Tvf.base_cutoff t
  in
  let square = Midi_mt32_wave.square_pitch in
  checkl "base cutoff of TVF cutoff 0, 50, 100"
    (List.map (fun c -> base [ (B.cutoff, c) ] ~base_pitch:square) [ 0; 50; 100 ])
    [ 78; 128; 178 ];
  checki "kept below the pitch" (base [ (B.cutoff, 100) ] ~base_pitch:Midi_mt32_wave.pitch_max) 120;
  (* keyfollow 2 (index 14, 42/16 of a level a key) less the pitch's
     keyfollow 1 (index 11, 21/16) *)
  let n = B.note ~key:72 [ (B.tvf_keyfollow, 14); (B.pitch_keyfollow, 11) ] in
  let t = Tvf.create () in
  Tvf.reset t n ~base_pitch:square;
  checki "keyfollow: an octave up" (Tvf.base_cutoff t) ((2056 + (21 * 12)) / 16);
  (* bias point 60 acts below key 93; level 6 takes 2/16 a key *)
  let n = B.note ~key:60 [ (B.tvf_bias_point, 60); (B.tvf_bias_level, 6) ] in
  let t = Tvf.create () in
  Tvf.reset t n ~base_pitch:square;
  checki "bias: 33 keys below" (Tvf.base_cutoff t) ((2056 - (33 * 2)) / 16);
  (* the envelope: depth 100 scales level 100 to 109 x 100 / 64 / 256
     of it *)
  let env = [ (B.tvf_depth, 100); (B.tvf_level 0, 100); (B.tvf_level 1, 100); (B.tvf_level 2, 100); (B.tvf_level 3, 100) ] in
  let n = B.note env in
  let t = Tvf.create () in
  Tvf.reset t n ~base_pitch:square;
  checki "envelope at once" (cutoff_level (Tvf.next t n)) (128 + (((109 * 100) / 64 * 100) / 256));
  let n = B.note ((B.cutoff, 100) :: (B.tvf_depth, 100) :: env) in
  let t = Tvf.create () in
  Tvf.reset t n ~base_pitch:square;
  checki "at most 240" (cutoff_level (Tvf.next t n)) 240;
  (* T1 40 to 66 levels: about 2^12 samples *)
  let n = B.note ((B.tvf_time 0, 40) :: env) in
  let t = Tvf.create () in
  Tvf.reset t n ~base_pitch:square;
  let k = calls_until (fun () -> Tvf.next t n) (fun v -> cutoff_level v = 128 + 66) in
  near_rel "TVF T1 40" (Float.of_int k) 4096. 0.1;
  (* depth 0: the base cutoff throughout *)
  let n = B.note [ (B.tvf_level 0, 100) ] in
  let t = Tvf.create () in
  Tvf.reset t n ~base_pitch:square;
  checki "depth 0" (cutoff_level (Tvf.next t n)) 128


let square = Midi_mt32_wave.square_pitch

let tvf ?(key = 60) ?(velocity = 64) ?(sustains = true) fields =
  let n = B.note ~key ~velocity ~sustains fields in
  let t = Tvf.create () in
  Tvf.reset t n ~base_pitch:square;
  (t, n)

(* the envelope's level over the base cutoff after one sample *)
let lift (t, n) = cutoff_level (Tvf.next t n) - Tvf.base_cutoff t

(* What the review found untested: the level's velocity, key, cap and
   floor terms, equal targets, no sustain, T5, the key on the times and
   the base cutoff's floor *)
let test_tvf_more () =
  let all_levels l = List.init 4 (fun i -> (B.tvf_level i, l)) in
  (* depth 50, sensitivity 100: (v x 100 / 64 + 9) x 50 / 64, then
     x 100 / 256 *)
  let level v = (((((v * 100) asr 6) + 9) * 50) asr 6 * 100) asr 8 in
  let env = (B.tvf_depth, 50) :: (B.tvf_velocity, 100) :: all_levels 100 in
  checkl "velocity 127 and 1" [ lift (tvf ~velocity:127 env); lift (tvf ~velocity:1 env) ] [ level 127; level 1 ];
  (* depth keyfollow 4 adds the key less 60 *)
  let env = (B.tvf_depth, 64) :: (B.tvf_depth_keyfollow, 4) :: all_levels 100 in
  checkl "depth keyfollow at keys 60 and 72"
    [ lift (tvf ~key:60 env); lift (tvf ~key:72 env) ]
    [ (109 * 100) asr 8; (121 * 100) asr 8 ];
  (* the scale stops at 255 and at 0 *)
  let env = (B.tvf_depth, 100) :: (B.tvf_velocity, 100) :: (B.tvf_depth_keyfollow, 4) :: all_levels 100 in
  checki "scale at most 255" (lift (tvf ~velocity:127 env)) ((255 * 100) asr 8);
  checki "scale at least 0" (lift (tvf ~key:12 ~velocity:1 env)) 0;
  (* a point equal to the one before moves one level down; from 0, up *)
  let env = (B.tvf_depth, 100) :: (B.tvf_time 1, 30) :: all_levels 100 in
  let t, n = tvf env in
  let top = (((109 * 100) asr 6) * 100) asr 8 in
  check "equal levels: one down"
    (calls_until ~limit:20_000 (fun () -> cutoff_level (Tvf.next t n)) (( = ) (Tvf.base_cutoff t + top - 1)) > 0);
  let t, n = tvf ((B.tvf_depth, 100) :: (B.tvf_time 1, 30) :: (B.tvf_level 0, 0) :: (B.tvf_level 1, 0) :: [ (B.tvf_level 3, 100) ]) in
  check "equal levels at 0: up to 1"
    (calls_until ~limit:20_000 (fun () -> cutoff_level (Tvf.next t n)) (( = ) (Tvf.base_cutoff t + 1)) > 0);
  (* without sustain the cutoff falls back to the base after L4 *)
  let env = (B.tvf_depth, 100) :: (B.tvf_time 4, 20) :: all_levels 100 in
  let t, n = tvf ~sustains:false env in
  check "no sustain: falls"
    (calls_until ~limit:20_000 (fun () -> cutoff_level (Tvf.next t n)) (( = ) (Tvf.base_cutoff t)) > 0);
  (* T5 52 down [top] levels: 2^13.5 samples for 255 of them *)
  let t, n = tvf (env @ [ (B.tvf_time 4, 52) ]) in
  for _ = 1 to 100 do
    ignore (Tvf.next t n)
  done;
  Tvf.start_decay t n;
  let k = calls_until (fun () -> cutoff_level (Tvf.next t n)) (( = ) (Tvf.base_cutoff t)) in
  near_rel "T5 52" (Float.of_int k) ((2. ** 13.5) *. Float.of_int top /. 255.) 0.1;
  (* the key at time keyfollow 4 takes 12 off T1 and T2 at key 84 *)
  let time ~key index =
    let fields = [ (B.tvf_depth, 100); (B.tvf_time_keyfollow, 4); (B.tvf_time index, 48) ] in
    let fields = if index = 0 then fields @ all_levels 100 else fields @ [ (B.tvf_level 0, 100) ] in
    let t, n = tvf ~key fields in
    let target = if index = 0 then top else 0 in
    if index > 0 then ignore (calls_until (fun () -> cutoff_level (Tvf.next t n)) (( = ) (Tvf.base_cutoff t + top)));
    calls_until (fun () -> cutoff_level (Tvf.next t n)) (( = ) (Tvf.base_cutoff t + target))
  in
  List.iter
    (fun index ->
      near_rel (Printf.sprintf "key 84 takes 12 off T%d" (index + 1))
        (Float.of_int (time ~key:84 index) /. Float.of_int (time ~key:60 index))
        (2. ** (-12. /. 8.))
        0.1)
    [ 0; 1 ];
  (* T2 0 down to L2: the device's jump, at once after the interrupt *)
  let t, n = tvf ((B.tvf_depth, 100) :: (B.tvf_level 0, 100) :: [ (B.tvf_level 3, 100) ]) in
  let base = Tvf.base_cutoff t in
  ignore (calls_until (fun () -> cutoff_level (Tvf.next t n)) (( = ) (base + top)));
  check "a jump down" (calls_until ~limit:12 (fun () -> cutoff_level (Tvf.next t n)) (( = ) base) > 0);
  (* the base cutoff stops at -2048 sixteenths: cutoff 0 with a deep bias *)
  let t, _ = tvf ~key:60 [ (B.cutoff, 0); (B.tvf_bias_point, 60); (B.tvf_bias_level, 0) ] in
  checki "base cutoff floor" (Tvf.base_cutoff t) 0

let run () =
  test_tvf ();
  test_tvf_more ()
