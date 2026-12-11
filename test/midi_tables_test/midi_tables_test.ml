(* RFC 0009 stage 2: the integer tables. Every entry far from a rounding
   boundary, so the integers do not depend on the host's libm or on fused
   multiply-add; octaves, decibels and timecents at known points. *)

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

module T = Midi_tables

(* A libm result may differ by an ulp or two; at the tables' largest
   values (2^31) an ulp is 4.8e-7 of the last place kept, so this is
   about two ulps. *)
let safe_margin = 1e-6

let near name got want ~tol =
  if abs (got - want) > tol then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %d want %d (+-%d)\n%!" name got want tol
  end

let test_margin () =
  let m = T.rounding_margin () in
  check (Printf.sprintf "every entry is %g from a rounding boundary (%g)" safe_margin m) (m > safe_margin)

let test_ratio () =
  checki "0 cents is 1" (T.ratio_q32 ~cents_q8:0) T.q32;
  checki "an octave up is 2" (T.ratio_q32 ~cents_q8:(1200 * 256)) (2 * T.q32);
  checki "two octaves down is a quarter" (T.ratio_q32 ~cents_q8:(-2400 * 256)) (T.q32 / 4);
  (* 2^(700/1200) = 1.4983070768766815 *)
  near "a fifth" (T.ratio_q32 ~cents_q8:(700 * 256)) 6435179895 ~tol:2;
  (* half a cent, between two entries: 2^(0.5/1200) x 2^32. A straight
     line between whole cents is off by 4e-8 of the value at most, within
     the 1e-7 the interface allows. *)
  near "half a cent" (T.ratio_q32 ~cents_q8:128) 4296207910 ~tol:(4296207910 / 10_000_000);
  (* below the octave: the octave and the place in it are floored *)
  near "a fifth down" (T.ratio_q32 ~cents_q8:(-700 * 256)) 2866546760 ~tol:2;
  (* 2^(-1/307200) x 2^32 = 4294957605.1 *)
  near "the smallest step down" (T.ratio_q32 ~cents_q8:(-1)) 4294957605 ~tol:200;
  let refused cents_q8 = match T.ratio_q32 ~cents_q8 with exception Invalid_argument _ -> true | _ -> false in
  check "24 octaves up is refused" (refused (24 * 1200 * 256));
  check "24 octaves down is kept" (not (refused (-24 * 1200 * 256)));
  check "past 24 octaves down is refused" (refused ((-24 * 1200 * 256) - 1))

let test_gain () =
  checki "0 cB is 1" (T.gain_q30 ~cb_q8:0) T.q30;
  checki "a negative attenuation is 1" (T.gain_q30 ~cb_q8:(-5)) T.q30;
  (* 60 dB is 1/1000 *)
  near "600 cB" (T.gain_q30 ~cb_q8:(600 * 256)) (T.q30 / 1000) ~tol:1;
  (* 10^(-60/200) = 0.5011872 *)
  near "60 cB" (T.gain_q30 ~cb_q8:(60 * 256)) 538145694 ~tol:1;
  checki "silent past the table" (T.gain_q30 ~cb_q8:(T.silent_cb * 256)) 0;
  (* half way between two entries is half way between their gains *)
  let g60 = T.gain_q30 ~cb_q8:(60 * 256) and g61 = T.gain_q30 ~cb_q8:(61 * 256) in
  checki "60.5 cB lies between 60 and 61" (T.gain_q30 ~cb_q8:((60 * 256) + 128)) (g60 + ((g61 - g60) / 2));
  let falls = ref true in
  for cb = 1 to (T.silent_cb * 256) - 1 do
    if T.gain_q30 ~cb_q8:cb > T.gain_q30 ~cb_q8:(cb - 1) then falls := false
  done;
  check "gain never rises with attenuation" !falls

let test_timecents () =
  checki "0 tc is one second" (T.samples_of_timecents ~rate:49716 0) 49716;
  checki "1200 tc is two" (T.samples_of_timecents ~rate:49716 1200) 99432;
  (* -12000 tc is 2^-10 s: 48.55 samples *)
  checki "-12000 tc" (T.samples_of_timecents ~rate:49716 (-12000)) 49;
  checki "-1200 tc rounds half up" (T.samples_of_timecents ~rate:3 (-1200)) 2;
  (* 49716 x 2^(-1/1200) = 49687.29; 49716 x 2^(-1201/1200) = 24843.65 *)
  checki "-1 tc" (T.samples_of_timecents ~rate:49716 (-1)) 49687;
  checki "-1201 tc" (T.samples_of_timecents ~rate:49716 (-1201)) 24844;
  let refused tc = match T.samples_of_timecents ~rate:49716 tc with exception Invalid_argument _ -> true | _ -> false in
  check "28800 tc is refused" (refused 28800);
  check "-28800 tc is kept" (not (refused (-28800)))

let test_curves () =
  checki "concave starts at 0" (T.concave_q16 0) 0;
  checki "concave ends at 1" (T.concave_q16 127) T.q16;
  checki "convex starts at 0" (T.convex_q16 0) 0;
  checki "convex ends at 1" (T.convex_q16 127) T.q16;
  (* 960 cB on the concave curve, counted down from 127, is
     40 log10 (v / 127) dB (8.4.1): v = 64 is 11.91 dB, 119.1 cB *)
  let cb v = 960 * T.concave_q16 (127 - v) / T.q16 in
  checki "velocity 64 is 119 cB" (cb 64) 119;
  checki "velocity 1 is 841 cB" (cb 1) 841;
  let rises f = List.for_all (fun v -> f (v + 1) > f v) (List.init 127 Fun.id) in
  check "concave rises" (rises T.concave_q16);
  check "convex rises" (rises T.convex_q16)

let test_sine () =
  checki "sin 0" (T.sin_q30 0) 0;
  checki "sin a quarter" (T.sin_q30 (T.turn / 4)) T.q30;
  checki "sin a half" (T.sin_q30 (T.turn / 2)) 0;
  checki "sin three quarters" (T.sin_q30 (3 * T.turn / 4)) (-T.q30);
  (* 5461 of 65536 is just under 30 degrees *)
  let phase = T.turn / 12 in
  let want = Float.sin (2. *. Float.pi *. Float.of_int phase /. Float.of_int T.turn) *. Float.of_int T.q30 in
  near "sin near 30 degrees" (T.sin_q30 phase) (Float.to_int (Float.round want)) ~tol:1;
  checki "cos 0" (T.cos_q30 0) T.q30;
  checki "a whole turn wraps" (T.sin_q30 (T.turn + (T.turn / 4))) T.q30

let test_inverse () =
  List.iter
    (fun cb_q8 ->
      let g = T.gain_q30 ~cb_q8 in
      let back = T.cb_q8_of_gain g in
      check (Printf.sprintf "cb_q8_of_gain finds %d's gain" cb_q8) (back <= cb_q8 && T.gain_q30 ~cb_q8:back = g))
    [ 1; 255; 256; 60 * 256; 600 * 256; 959 * 256; 1439 * 256 ];
  checki "full gain is 0 cB" (T.cb_q8_of_gain T.q30) 0;
  checki "no gain is the table's end" (T.cb_q8_of_gain 0) (T.silent_cb * 256)

let () =
  test_margin ();
  test_curves ();
  test_sine ();
  test_inverse ();
  test_ratio ();
  test_gain ();
  test_timecents ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end;
  print_endline "MIDI tables: all passed"
