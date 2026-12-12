(* RFC 0009 stage 2: a General MIDI channel's settings. Power-on values,
   bank select taking effect at the program change, RPN 0/1/2 through data
   entry, NRPN dropped, reset all controllers per RP-015. *)

let failed = ref 0

let checki name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %d want %d\n%!" name got want
  end

module C = Midi_channel

let rpn c n = C.control c 101 (n lsr 7); C.control c 100 (n land 0x7F)

let test_power_on () =
  let c = C.create () in
  checki "volume" (C.controller c 7) 100;
  checki "pan" (C.controller c 10) 64;
  checki "expression" (C.controller c 11) 127;
  checki "modulation" (C.controller c 1) 0;
  checki "bend range 2 semitones" (C.bend_range_cents c) 200;
  checki "bend centre is no offset" (C.bend_cents_q8 c) 0;
  checki "no tuning" (C.tuning_cents_q8 c) 0

let test_bank () =
  let c = C.create () in
  C.control c 0 8;
  checki "bank waits for the program change" (C.bank c) 0;
  C.set_program c 5;
  checki "program" (C.program c) 5;
  checki "bank 8" (C.bank c) 8;
  C.control c 0 0;
  checki "still bank 8" (C.bank c) 8

let test_rpn () =
  let c = C.create () in
  rpn c 0;
  C.control c 6 12;
  C.control c 38 50;
  checki "bend range 12 semitones 50 cents" (C.bend_range_cents c) 1250;
  C.set_bend c 16383;
  checki "full bend up is the range less one step" (C.bend_cents_q8 c) ((8191 * 1250 * 256) asr 13);
  C.set_bend c 0;
  checki "full bend down is the range" (C.bend_cents_q8 c) (-1250 * 256);
  rpn c 2;
  C.control c 6 66;
  checki "coarse tuning +2 semitones" (C.tuning_cents_q8 c) (200 * 256);
  C.control c 38 50;
  checki "CC38 does nothing to coarse tuning" (C.tuning_cents_q8 c) (200 * 256);
  rpn c 1;
  C.control c 6 0x60;
  C.control c 38 0;
  (* 6000h is 4096 above the centre: 50 cents *)
  checki "fine tuning +50 cents" (C.tuning_cents_q8 c) ((200 + 50) * 256);
  C.control c 38 64;
  (* 6040h: 4160 steps of 25/8 *)
  checki "CC38 sets the low seven bits" (C.tuning_cents_q8 c) ((200 * 256) + ((4160 * 25) asr 3));
  C.control c 6 0x40;
  checki "CC6 keeps the low seven bits" (C.tuning_cents_q8 c) ((200 * 256) + ((64 * 25) asr 3));
  rpn c 0x3FFF;
  C.control c 6 1;
  checki "the null RPN takes nothing" (C.bend_range_cents c) 1250;
  rpn c 0;
  C.control c 99 0;
  C.control c 98 0;
  C.control c 6 3;
  checki "NRPN data is dropped" (C.bend_range_cents c) 1250;
  rpn c 0;
  C.control c 98 0;
  C.control c 6 3;
  checki "CC98 alone selects NRPN" (C.bend_range_cents c) 1250;
  rpn c 0;
  C.control c 6 5;
  checki "CC6 alone keeps the cents" (C.bend_range_cents c) 550

let test_reset () =
  let c = C.create () in
  C.control c 7 30;
  C.control c 10 0;
  C.control c 1 90;
  C.control c 11 40;
  C.control c 64 127;
  C.control c 65 127;
  C.control c 66 127;
  C.control c 67 127;
  C.set_pressure c 50;
  C.set_key_pressure c ~key:60 20;
  C.set_bend c 0;
  rpn c 0;
  C.control c 6 7;
  C.set_program c 9;
  C.control c 121 0;
  checki "modulation reset" (C.controller c 1) 0;
  checki "expression reset" (C.controller c 11) 127;
  checki "sustain reset" (C.controller c 64) 0;
  checki "portamento reset" (C.controller c 65) 0;
  checki "sostenuto reset" (C.controller c 66) 0;
  checki "soft pedal reset" (C.controller c 67) 0;
  checki "RPN select reset (MSB)" (C.controller c 101) 127;
  checki "RPN select reset (LSB)" (C.controller c 100) 127;
  checki "pressure reset" (C.pressure c) 0;
  checki "key pressure reset" (C.key_pressure c ~key:60) 0;
  checki "bend reset" (C.bend c) 8192;
  checki "volume stays" (C.controller c 7) 30;
  checki "pan stays" (C.controller c 10) 0;
  checki "program stays" (C.program c) 9;
  checki "bend range stays" (C.bend_range_cents c) 700;
  C.control c 6 1;
  checki "no parameter selected after a reset" (C.bend_range_cents c) 700;
  C.power_on c;
  checki "power on: volume" (C.controller c 7) 100;
  checki "power on: program" (C.program c) 0;
  checki "power on: bend range" (C.bend_range_cents c) 200

let () =
  test_power_on ();
  test_bank ();
  test_rpn ();
  test_reset ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end;
  print_endline "MIDI channel: all passed"
