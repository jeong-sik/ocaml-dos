(* RFC 0009 stage 2: MIDI bytes as messages. Running status, real time
   bytes between any two bytes, system exclusive completed by F7h and
   dropped when another status byte cuts it off, system common messages
   cancelling running status, the length limit. *)

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

module P = Midi_parser

let events bytes =
  let p = P.create () in
  (p, List.filter_map (P.feed p) bytes)

let same name bytes want =
  let _, got = events bytes in
  check name (got = want)

let on channel key velocity = P.Note_on { channel; key; velocity }
let off channel key velocity = P.Note_off { channel; key; velocity }

let test_channel_messages () =
  same "note on" [ 0x93; 60; 100 ] [ on 3 60 100 ];
  same "velocity 0 is a note off of 40h" [ 0x90; 60; 0 ] [ off 0 60 0x40 ];
  same "note off keeps its velocity" [ 0x8F; 61; 5 ] [ off 15 61 5 ];
  same "key pressure" [ 0xA1; 70; 9 ] [ P.Key_pressure { channel = 1; key = 70; pressure = 9 } ];
  same "control" [ 0xB2; 7; 90 ] [ P.Control { channel = 2; controller = 7; value = 90 } ];
  same "program takes one byte" [ 0xC4; 19; 20 ] [ P.Program { channel = 4; program = 19 }; P.Program { channel = 4; program = 20 } ];
  same "channel pressure" [ 0xD5; 33 ] [ P.Channel_pressure { channel = 5; pressure = 33 } ];
  same "pitch bend, low seven bits first" [ 0xE6; 0x01; 0x40 ] [ P.Pitch_bend { channel = 6; value = 8193 } ]

let test_running_status () =
  same "data bytes reuse the status" [ 0x90; 60; 100; 64; 90; 67; 0 ] [ on 0 60 100; on 0 64 90; off 0 67 0x40 ];
  same "data with nothing remembered is dropped" [ 60; 100; 0x90; 62; 1 ] [ on 0 62 1 ];
  same "system common forgets the status" [ 0x90; 60; 100; 0xF6; 62; 100 ] [ on 0 60 100 ];
  same "system exclusive forgets the status" [ 0x90; 60; 100; 0xF0; 1; 0xF7; 62; 100 ] [ on 0 60 100; P.Sysex "\001" ];
  same "a new status drops an unfinished message" [ 0x90; 60; 0x91; 61; 2 ] [ on 1 61 2 ]

let test_real_time () =
  same "clock inside a message" [ 0x90; 0xF8; 60; 0xFE; 100 ] [ on 0 60 100 ];
  same "real time keeps running status" [ 0x90; 60; 100; 0xFA; 62; 100 ] [ on 0 60 100; on 0 62 100 ];
  same "real time inside system exclusive" [ 0xF0; 0x41; 0xF8; 0x10; 0xFF; 0xF7 ] [ P.Sysex "\x41\x10" ];
  same "system reset is dropped" [ 0xFF; 0x90; 60; 100 ] [ on 0 60 100 ]

let dropped bytes =
  let p, _ = events bytes in
  P.dropped_sysex p

let test_sysex () =
  same "F0h to F7h" [ 0xF0; 0x41; 0x10; 0x16; 0x12; 0xF7 ] [ P.Sysex "\x41\x10\x16\x12" ];
  same "empty" [ 0xF0; 0xF7 ] [ P.Sysex "" ];
  let cut = [ 0xF0; 0x7E; 0x90; 60; 100 ] in
  same "cut off by a channel status, which then starts its message" cut [ on 0 60 100 ];
  check "the cut message is counted" (dropped cut = 1);
  same "cut off by system common" [ 0xF0; 0x01; 0xF3; 5; 0x90; 1; 1 ] [ on 0 1 1 ];
  same "a lone F7h is nothing" [ 0xF7; 0x90; 60; 1 ] [ on 0 60 1 ];
  same "F0h inside F0h cuts the first" [ 0xF0; 1; 0xF0; 2; 0xF7 ] [ P.Sysex "\002" ];
  check "and counts it" (dropped [ 0xF0; 1; 0xF0; 2; 0xF7 ] = 1)

(* Data bytes after a system common message would be notes if the running
   status survived it. *)
let test_system_common () =
  same "song position cancels running status" [ 0x90; 60; 100; 0xF2; 61; 1; 62; 1 ] [ on 0 60 100 ];
  same "quarter frame cancels running status" [ 0x90; 60; 100; 0xF1; 61; 1 ] [ on 0 60 100 ];
  same "song select cancels running status" [ 0x90; 60; 100; 0xF3; 61; 1 ] [ on 0 60 100 ];
  same "tune request cancels running status" [ 0x90; 60; 100; 0xF6; 61; 1 ] [ on 0 60 100 ];
  same "F4h and F5h cancel running status" [ 0x90; 60; 100; 0xF4; 61; 1; 0xF5; 62; 1 ] [ on 0 60 100 ];
  same "a lone F7h cancels running status" [ 0x90; 60; 100; 0xF7; 62; 100 ] [ on 0 60 100 ];
  same "a channel status after them reads its data" [ 0xF2; 1; 2; 0x90; 61; 1 ] [ on 0 61 1 ]

let test_limit () =
  let body n = List.init n (fun i -> i land 0x7F) in
  let p, got = events ((0xF0 :: body P.sysex_limit) @ [ 0xF7 ]) in
  check "a message of the limit is kept"
    (match got with [ P.Sysex s ] -> String.length s = P.sysex_limit | _ -> false);
  check "nothing dropped" (P.dropped_sysex p = 0);
  let p, got = events ((0xF0 :: body (P.sysex_limit + 1)) @ [ 0xF7; 0x90; 60; 1 ]) in
  check "one byte more drops the message whole" (got = [ on 0 60 1 ]);
  check "counted once" (P.dropped_sysex p = 1);
  let _, got = events ((0xF0 :: body (P.sysex_limit + 1)) @ [ 0xF7; 0xF0; 5; 0xF7 ]) in
  check "the next message after a dropped one is whole" (got = [ P.Sysex "\005" ]);
  let p = P.create () in
  check "a byte past 255 is refused"
    (match P.feed p 256 with exception Invalid_argument _ -> true | _ -> false)

let () =
  test_channel_messages ();
  test_running_status ();
  test_real_time ();
  test_sysex ();
  test_system_common ();
  test_limit ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end;
  print_endline "MIDI parser: all passed"
