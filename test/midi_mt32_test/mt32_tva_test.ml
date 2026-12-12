(* The TVA of one partial, measured from the attenuation it gives the
   wave generator sample by sample. *)

open Mt32_fixture
module T = Midi_mt32_tables
module R = Midi_mt32_ramp
module Tva = Midi_mt32_tva
module B = Mt32_timbre_builder

(* the attenuation of an amplitude level *)
let at_level l = 65544 - (l * 256)

let tva n =
  let t = Tva.create () in
  Tva.reset t n;
  t

let settle t n k =
  for _ = 1 to k do
    ignore (Tva.next t n)
  done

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
    calls_until (fun () -> Tva.next t n) (( = ) (at_level 255)) - 8
  in
  let slow = attack [] in
  near_rel "T1 40: 2^12 samples" (Float.of_int slow) 4096. 0.1;
  let fast = attack ~velocity:127 [ (B.tva_time_velocity, 4) ] in
  near_rel "velocity 127 takes 15 off T1" (Float.of_int fast /. Float.of_int slow) (2. ** (-15. /. 8.)) 0.1;
  (* T2 48 down 100 levels, shortened by the key at keyfollow 4 *)
  let second key =
    let n = B.note ~key [ (B.tva_time 1, 48); (B.tva_level 1, 0); (B.tva_time_keyfollow, 4) ] in
    let t = tva n in
    settle t n 20;
    calls_until (fun () -> Tva.next t n) (( = ) (at_level 155))
  in
  let middle = second 60 in
  near_rel "T2 48: 2^13 samples" (Float.of_int middle) 8192. 0.1;
  near_rel "key 84 takes 12 off T2" (Float.of_int (second 84) /. Float.of_int middle) (2. ** (-12. /. 8.)) 0.1;
  (* held at L4 until note-off, then down to 0 in T5: 8 more is twice as long *)
  let release t5 =
    let n = B.note [ (B.tva_time 4, t5) ] in
    let t = tva n in
    settle t n 100;
    let held = Tva.next t n in
    Tva.start_decay t n;
    let k = calls_until (fun () -> Tva.next t n) (( = ) (at_level 0)) in
    (held, k)
  in
  let held, k52 = release 52 in
  checki "held at L4" held (at_level 255);
  let _, k60 = release 60 in
  near_rel "T5 52: 2^13.5 samples" (Float.of_int k52) (2. ** 13.5) 0.1;
  near_rel "T5 60 against 52" (Float.of_int k60 /. Float.of_int k52) 2. 0.05;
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
  let k = calls_until (fun () -> Tva.next t n) (( = ) (at_level 0)) in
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
  check "L3 and L4 0: down to silence" (calls_until (fun () -> Tva.next t n) (( = ) (at_level 0)) > 0);
  settle t n 20;
  check "L3 and L4 0: ends" (not (Tva.playing t));
  (* abort: down to level 64 at the fastest speed, about 1.8 levels a
     sample, then the end *)
  let n = B.note [] in
  let t = tva n in
  settle t n 100;
  Tva.start_abort t;
  let k = calls_until (fun () -> Tva.next t n) (( = ) (at_level 64)) in
  near_rel "abort: 191 levels" (Float.of_int k) (191. *. 262144. /. 480769.) 0.02;
  check "abort: still sounding" (Tva.playing t);
  settle t n 8;
  check "abort: ends" (not (Tva.playing t))


(* What the review found untested: the other cuts, equal targets, the
   attack's floor, a note-off during an abort, and the held level's
   follow *)
let test_tva_more () =
  let system = B.system () in
  system.master_volume <- 50;
  let n = B.note ~system [] in
  checki "master volume 50" (Tva.next (tva n) n) (at_level (255 - T.master_cut 50));
  let n = B.note [ (B.level, 50) ] in
  checki "TVA level 50" (Tva.next (tva n) n) (at_level (255 - T.level_cut 50));
  let n = B.note ~key:60 [ (B.bias_point2, 60); (B.bias_level2, 0) ] in
  checki "bias point 2" (Tva.next (tva n) n) (at_level 100);
  (* a point equal to the one before moves one level down *)
  let n = B.note [ (B.tva_time 1, 30) ] in
  let t = tva n in
  check "equal levels: one down" (calls_until ~limit:20_000 (fun () -> Tva.next t n) (( = ) (at_level 254)) > 0);
  (* and from 0 to level 1 *)
  let part = B.part () in
  part.volume <- 0;
  check "fixture: volume 0 takes the whole basic level" (T.level_cut 0 >= 155);
  let n = B.note ~part [ (B.tva_level 0, 0); (B.tva_level 1, 0); (B.tva_time 1, 30) ] in
  let t = tva n in
  check "equal levels at 0: up to 1" (calls_until ~limit:2_000 (fun () -> Tva.next t n) (( = ) (at_level 1)) > 0);
  (* velocity takes T1 1 below 0: it stays 1, a ramp and not a jump *)
  let n = B.note ~velocity:127 [ (B.tva_time 0, 1); (B.tva_time_velocity, 4) ] in
  let t = tva n in
  check "T1 never below 1" (calls_until (fun () -> Tva.next t n) (( = ) (at_level 255)) > 40);
  (* with every level 0 the first point already goes to silence, as
     Munt has it; Munt notes the ROM lacks this case (TVA.cpp:288) *)
  let silent = List.init 4 (fun i -> (B.tva_level i, 0)) in
  let n = B.note ((B.tva_time 0, 30) :: silent) in
  let t = tva n in
  settle t n 900;
  check "all levels 0: T1 already falls" (Tva.next t n > at_level 120);
  (* L2-L4 0: the second point goes to silence *)
  let n = B.note ((B.tva_time 1, 30) :: (B.tva_level 0, 100) :: List.tl silent) in
  let t = tva n in
  settle t n 900;
  check "L2-L4 0: T2 falls" (Tva.next t n > at_level 170);
  (* T5 0 ends at once: an increment of 1 upwards towards a lower target *)
  let n = B.note [] in
  let t = tva n in
  settle t n 100;
  Tva.start_decay t n;
  checki "T5 0: silent at once" (Tva.next t n) (at_level 0);
  (* a note-off during an abort leaves the abort alone *)
  let n = B.note [ (B.tva_time 4, 100) ] in
  let t = tva n in
  settle t n 100;
  Tva.start_abort t;
  Tva.start_decay t n;
  check "note-off in an abort" (calls_until ~limit:300 (fun () -> Tva.next t n) (( = ) (at_level 64)) > 0);
  (* the volume moves only a held level, not one on its way to L4 *)
  let fields = [ (B.tva_time 3, 60); (B.tva_level 3, 50) ] in
  let part = B.part () in
  let moved = B.note ~part fields and still = B.note fields in
  let a = tva moved and b = tva still in
  settle a moved 100;
  settle b still 100;
  part.volume <- 50;
  let same = ref true in
  for k = 1 to 2000 do
    if k mod 8 = 0 then Tva.recalc_sustain a moved;
    if Tva.next a moved <> Tva.next b still then same := false
  done;
  check "recalc leaves the way to L4" !same;
  (* a held level follows at time_log(distance) - 2 *)
  let part = B.part () in
  let n = B.note ~part [] in
  let t = tva n in
  settle t n 100;
  part.volume <- 50;
  Tva.recalc_sustain t n;
  let cut = T.level_cut 50 in
  let k = calls_until (fun () -> Tva.next t n) (( = ) (at_level (255 - cut))) in
  let r = R.create () in
  R.reset r;
  R.start r ~target:255 ~increment:(0x80 lor 127);
  ignore (R.next r);
  R.start r ~target:(255 - cut) ~increment:(0x80 lor (T.time_log cut - 2));
  let want = calls_until (fun () -> R.next r) (( = ) ((255 - cut) lsl R.fraction_bits)) in
  checki "held: follow speed" k want

let run () =
  test_tva ();
  test_tva_more ()
