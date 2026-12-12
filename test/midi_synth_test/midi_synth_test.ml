(* RFC 0009 stage 2: the sound module without sound data. Bytes are read
   and dropped; every sample is 0 on both sides and in mono. *)

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

module S = Midi_synth

let test_silent () =
  let s = S.create ~rate:49716 ~tick:0 S.Silent in
  check "rate" (S.rate s = 49716);
  check "0 before the first sample" (S.left s = 0 && S.right s = 0 && S.mono s = 0);
  (* a note on, a program change, a GM System On and a long note *)
  List.iter (S.byte s) [ 0xC0; 0; 0x90; 60; 127; 0xF0; 0x7E; 0x7F; 0x09; 0x01; 0xF7 ];
  let loud = ref 0 in
  for _ = 1 to 4096 do
    S.sample s;
    loud := max !loud (max (abs (S.left s)) (max (abs (S.right s)) (abs (S.mono s))))
  done;
  check "silent" (!loud = 0);
  check "nothing clipped" (S.clipped s = 0);
  check "a zero rate is refused"
    (match S.create ~rate:0 ~tick:0 S.Silent with exception Invalid_argument _ -> true | _ -> false);
  check "a negative tick is refused"
    (match S.create ~rate:49716 ~tick:(-1) S.Silent with exception Invalid_argument _ -> true | _ -> false);
  check "no MT-32 counts" (S.dropped_bytes s = 0 && S.overflowed s = 0);
  (* the bytes reach the parser: a cut-off and an oversize message count *)
  let s = S.create ~rate:49716 ~tick:0 S.Silent in
  List.iter (S.byte s) [ 0xF0; 0x41; 0x90; 60; 1 ];
  check "a cut-off system exclusive is counted" (S.dropped_sysex s = 1);
  S.byte s 0xF0;
  for _ = 0 to Midi_parser.sysex_limit do
    S.byte s 0
  done;
  S.byte s 0xF7;
  check "an oversize one too" (S.dropped_sysex s = 2);
  check "a byte past 255 is refused" (match S.byte s 256 with exception Invalid_argument _ -> true | () -> false)

let () =
  test_silent ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end;
  print_endline "MIDI synth (silent): all passed"
