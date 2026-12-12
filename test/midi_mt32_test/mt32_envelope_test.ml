(* The TVA and TVF of one partial, measured from what they give the
   wave generator sample by sample. *)

open Mt32_fixture
module T = Midi_mt32_tables
module Tva = Midi_mt32_tva
module Tvf = Midi_mt32_tvf
module B = Mt32_timbre_builder

let near name got want tolerance =
  if Float.abs (got -. want) > tolerance *. Float.abs want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %g want %g (+-%g%%)\n%!" name got want (tolerance *. 100.)
  end

(* the attenuation of an amplitude level *)
let at_level l = 65544 - (l * 256)

let tva n =
  let t = Tva.create () in
  Tva.reset t n;
  t

(* samples until [f] holds of the sample, at most [limit] *)
let until ?(limit = 1_000_000) next f =
  let rec go k = if k > limit then -1 else if f (next ()) then k else go (k + 1) in
  go 1

let settle t n k =
  for _ = 1 to k do
    ignore (Tva.next t n)
  done

let test_note () =
  let d point key = Midi_mt32_note.bias_distance ~point key in
  checkl "bias distance" [ d 60 60; d 60 93; d 60 100; d 74 50; d 74 43; d 74 20 ] [ 33; 0; 0; 7; 0; 0 ];
  let k keyfollow key = Midi_mt32_note.key_time ~keyfollow key in
  checkl "key time" [ k 0 108; k 1 108; k 4 108; k 4 12; k 2 59 ] [ 0; 3; 24; -24; -1 ]

let test_tva () =
  let n = B.note [] in
  let t = tva n in
  checki "full level at once" (Tva.next t n) (at_level 255);
  (* the basic level loses what the volumes take off *)
  let part = B.part () in
  part.volume <- 50;
  let n = B.note ~part [] in
  let t = tva n in
  checki "part volume 50" (Tva.next t n) (at_level (255 - T.level_cut 50));
  let n = B.note ~part ~ring_slave:true [] in
  let t = tva n in
  checki "a ring slave keeps the volume" (Tva.next t n) (at_level 255);
  let part = B.part () in
  part.expression <- 50;
  let n = B.note ~part [] in
  let t = tva n in
  checki "expression 50" (Tva.next t n) (at_level (255 - T.level_cut 50));
  (* resonance takes half itself off *)
  let n = B.note [ (B.resonance, 30) ] in
  let t = tva n in
  checki "resonance 30" (Tva.next t n) (at_level 240);
  (* sensitivity 100: velocity 127 takes 1 off, velocity 1 takes 100 *)
  let velocity v =
    let n = B.note ~velocity:v [ (B.tva_velocity, 100) ] in
    Tva.next (tva n) n
  in
  checkl "velocity 127 and 1" [ velocity 127; velocity 1 ] [ at_level 254; at_level 155 ];
  let n = B.note ~rhythm_level:0 [] in
  let t = tva n in
  checki "rhythm level 0" (Tva.next t n) (at_level 100);
  (* bias: a point below 64 cuts the keys below point + 33 *)
  let n = B.note ~key:60 [ (B.bias_point1, 60); (B.bias_level1, 0) ] in
  let t = tva n in
  checki "bias cuts below its key" (Tva.next t n) (at_level 100);
  let n = B.note ~key:100 [ (B.bias_point1, 60); (B.bias_level1, 0) ] in
  let t = tva n in
  checki "bias leaves keys above" (Tva.next t n) (at_level 255);
  (* T1 40 from the basic level 155 to 255: about 2^(7 + 40/8) samples,
     after the basic level's interrupt *)
  let attack ?(velocity = 64) fields =
    let n = B.note ~velocity ((B.tva_time 0, 40) :: fields) in
    let t = tva n in
    until (fun () -> Tva.next t n) (( = ) (at_level 255)) - 8
  in
  let slow = attack [] in
  near "T1 40: 2^12 samples" (Float.of_int slow) 4096. 0.1;
  let fast = attack ~velocity:127 [ (B.tva_time_velocity, 4) ] in
  near "velocity 127 takes 15 off T1" (Float.of_int fast /. Float.of_int slow) (2. ** (-15. /. 8.)) 0.1;
  (* T2 48 down 100 levels, shortened by the key at keyfollow 4 *)
  let second key =
    let n = B.note ~key [ (B.tva_time 1, 48); (B.tva_level 1, 0); (B.tva_time_keyfollow, 4) ] in
    let t = tva n in
    settle t n 20;
    until (fun () -> Tva.next t n) (( = ) (at_level 155))
  in
  let middle = second 60 in
  near "T2 48: 2^13 samples" (Float.of_int middle) 8192. 0.1;
  near "key 84 takes 12 off T2" (Float.of_int (second 84) /. Float.of_int middle) (2. ** (-12. /. 8.)) 0.1;
  (* held at L4 until note-off, then down to 0 in T5: 8 more is twice as long *)
  let release t5 =
    let n = B.note [ (B.tva_time 4, t5) ] in
    let t = tva n in
    settle t n 100;
    let held = Tva.next t n in
    Tva.start_decay t n;
    let k = until (fun () -> Tva.next t n) (( = ) (at_level 0)) in
    (held, k)
  in
  let held, k52 = release 52 in
  checki "held at L4" held (at_level 255);
  let _, k60 = release 60 in
  near "T5 52: 2^13.5 samples" (Float.of_int k52) (2. ** 13.5) 0.1;
  near "T5 60 against 52" (Float.of_int k60 /. Float.of_int k52) 2. 0.05;
  (* a held level follows the volume *)
  let part = B.part () in
  let n = B.note ~part [] in
  let t = tva n in
  settle t n 100;
  part.volume <- 50;
  for k = 1 to 4000 do
    if k mod 8 = 0 then Tva.recalc_sustain t n;
    ignore (Tva.next t n)
  done;
  checki "held: follows the volume" (Tva.next t n) (at_level (255 - T.level_cut 50));
  (* without sustain it falls once at L4; an L4 of 0 ends the note *)
  let n = B.note ~sustains:false [ (B.tva_time 4, 20) ] in
  let t = tva n in
  let k = until (fun () -> Tva.next t n) (( = ) (at_level 0)) in
  check "no sustain: falls to 0" (k > 0);
  settle t n 20;
  check "no sustain: ends" (not (Tva.playing t));
  let n = B.note [ (B.tva_level 3, 0) ] in
  let t = tva n in
  settle t n 100;
  check "L4 0 ends" (not (Tva.playing t));
  (* L3 and L4 0: the third point goes to silence, not to the basic level *)
  let n = B.note [ (B.tva_time 2, 30); (B.tva_level 2, 0); (B.tva_level 3, 0) ] in
  let t = tva n in
  check "L3 and L4 0: down to silence" (until (fun () -> Tva.next t n) (( = ) (at_level 0)) > 0);
  settle t n 20;
  check "L3 and L4 0: ends" (not (Tva.playing t));
  (* abort: down to level 64 at the fastest speed, about 1.8 levels a
     sample, then the end *)
  let n = B.note [] in
  let t = tva n in
  settle t n 100;
  Tva.start_abort t;
  let k = until (fun () -> Tva.next t n) (( = ) (at_level 64)) in
  near "abort: 191 levels" (Float.of_int k) (191. *. 262144. /. 480769.) 0.02;
  check "abort: still sounding" (Tva.playing t);
  settle t n 8;
  check "abort: ends" (not (Tva.playing t))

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
  let k = until (fun () -> Tvf.next t n) (fun v -> cutoff_level v = 128 + 66) in
  near "TVF T1 40" (Float.of_int k) 4096. 0.1;
  (* depth 0: the base cutoff throughout *)
  let n = B.note [ (B.tvf_level 0, 100) ] in
  let t = Tvf.create () in
  Tvf.reset t n ~base_pitch:square;
  checki "depth 0" (cutoff_level (Tvf.next t n)) 128

let run () =
  test_note ();
  test_tva ();
  test_tvf ()
