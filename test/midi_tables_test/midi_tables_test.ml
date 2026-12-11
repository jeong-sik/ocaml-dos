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
   values (2^31) an ulp is 2.4e-7 of the last place kept. *)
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
  check "past 24 octaves is refused"
    (match T.ratio_q32 ~cents_q8:(24 * 1200 * 256) with exception Invalid_argument _ -> true | _ -> false)

let test_gain () =
  checki "0 cB is 1" (T.gain_q30 ~cb_q8:0) T.q30;
  checki "a negative attenuation is 1" (T.gain_q30 ~cb_q8:(-5)) T.q30;
  (* 60 dB is 1/1000 *)
  near "600 cB" (T.gain_q30 ~cb_q8:(600 * 256)) (T.q30 / 1000) ~tol:1;
  (* 10^(-60/200) = 0.5011872 *)
  near "60 cB" (T.gain_q30 ~cb_q8:(60 * 256)) 538145694 ~tol:1;
  checki "silent past the table" (T.gain_q30 ~cb_q8:(T.silent_cb * 256)) 0;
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
  checki "-1200 tc rounds half up" (T.samples_of_timecents ~rate:3 (-1200)) 2

let () =
  test_margin ();
  test_ratio ();
  test_gain ();
  test_timecents ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end;
  print_endline "MIDI tables: all passed"
