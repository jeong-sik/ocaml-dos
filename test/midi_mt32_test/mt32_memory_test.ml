(* The MT-32's memory: the power-on state, DT1 writes and their
   checksum, device-relative writes, what a write to each area does,
   All Reset and program change. *)

open Mt32_fixture
module R = Midi_mt32_rom
module Mem = Midi_mt32_memory
module B = Mt32_rom_builder

let rom = lazy (B.rom ())
let fresh () = Mem.create (R.profile (Lazy.force rom))
let rom_timbres () = R.timbres (Lazy.force rom)

let patch_temp = 0x030000
let rhythm_temp = 0x030110
let timbre_temp = 0x040000
let patches = 0x050000
let timbre_memory = 0x080000
let system = 0x100000

let peek m a = match Mem.peek m ~rom_timbres:(rom_timbres ()) a with Some v -> v | None -> -1
let peeks m base n = List.init n (fun i -> peek m (address base i))
let timbre_bytes i = List.init R.timbre_size (fun j -> Char.code (R.timbres (Lazy.force rom)).[(i * 256) + j])

(* A Roland DT1 message as the parser hands it over: 41h dev 16h cmd,
   the address, the data and a checksum that makes them sum to a
   multiple of 128, computed here on its own. *)
let message ?(device = 0x10) ?(command = 0x12) ?(spoil = 0) body =
  let sum = List.fold_left ( + ) 0 body in
  let checksum = (((128 - (sum mod 128)) mod 128) + spoil) mod 128 in
  String.concat "" (List.map (fun v -> String.make 1 (Char.chr v)) ([ 0x41; device; 0x16; command ] @ body @ [ checksum ]))

let dt1 ?device ?command ?spoil a data =
  message ?device ?command ?spoil ([ a lsr 16; (a lsr 8) land 0x7F; a land 0x7F ] @ data)

let send ?device ?command ?spoil m a data = Mem.sysex m (dt1 ?device ?command ?spoil a data)

let show_change = function
  | Mem.Timbre_reloaded p -> Printf.sprintf "reloaded %d" p
  | Assignment_touched p -> Printf.sprintf "assignment %d" p

let show = function
  | Mem.Ignored -> "ignored"
  | Bad_checksum -> "bad checksum"
  | Other_command c -> Printf.sprintf "command %02x" c
  | Reset -> "reset"
  | Written { changes; dropped } ->
    Printf.sprintf "written [%s] dropped %d" (String.concat "; " (List.map show_change changes)) dropped

let outcome name got want = checks name (show got) (show want)
let written ?(dropped = 0) changes = Mem.Written { changes; dropped }

let test_power_on () =
  let m = fresh () in
  List.iteri
    (fun p program ->
      let n = Printf.sprintf "part %d patch temp" p in
      checkl n
        (peeks m (address patch_temp (16 * p)) 16)
        [ program / 64; program mod 64; 24; 50; 12; 0; 1; 0; 80; List.nth B.pan p; 0; 127; 0; 0; 0; 0 ];
      checkl (Printf.sprintf "part %d timbre temp" p) (peeks m (address timbre_temp (246 * p)) 246) (timbre_bytes program))
    B.programs;
  checkl "rhythm patch temp" (peeks m (address patch_temp 128) 16) [ 0; 0; 24; 50; 12; 0; 1; 0; 80; 9; 0; 127; 0; 0; 0; 0 ];
  checkl "patch 0" (peeks m patches 8) [ 0; 0; 24; 50; 12; 0; 1; 0 ];
  checkl "patch 127" (peeks m (address patches (8 * 127)) 8) [ 1; 63; 24; 50; 12; 0; 1; 0 ];
  checkl "system" (peeks m system 23) ([ 0x4A; 0; 5; 3 ] @ B.reserve @ [ 1; 2; 3; 4; 5; 6; 7; 8; 9 ] @ [ 100 ]);
  (* the ROM's rhythm setup as it is, without the maxima *)
  checkl "rhythm setup" (peeks m rhythm_temp (85 * 4)) (List.init (85 * 4) (fun n -> B.key_byte ~key:(n / 4) ~cell:(n mod 4)));
  checkl "timbre memory" (peeks m timbre_memory (64 * 256)) (List.init (64 * 256) (fun _ -> 0));
  checkl "channel 1" (Mem.parts_of_channel m 0) [];
  checkl "channel 2" (Mem.parts_of_channel m 1) [ 0 ];
  checkl "channel 9" (Mem.parts_of_channel m 8) [ 7 ];
  checkl "channel 10" (Mem.parts_of_channel m 9) [ 8 ];
  checki "master tune" (Mem.master_tune m) 0;
  check "display not kept" (peek m 0x200000 = -1);
  check "no area" (peek m 0x060000 = -1);
  check "after timbre temp" (peek m (address timbre_temp (8 * 246)) = -1)

let test_messages () =
  let m = fresh () in
  outcome "master volume" (send m (address system 22) [ 50 ]) (written []);
  checki "master volume set" (peek m (address system 22)) 50;
  outcome "bad checksum" (send ~spoil:1 m (address system 22) [ 60 ]) Bad_checksum;
  (* off by 64: right in the low six bits only *)
  outcome "checksum off by 64" (send ~spoil:64 m (address system 22) [ 60 ]) Bad_checksum;
  checki "bad checksum writes nothing" (peek m (address system 22)) 50;
  outcome "device 11h" (send ~device:0x11 m (address system 22) [ 60 ]) Ignored;
  outcome "GM System On" (Mem.sysex m "\x7E\x7F\x09\x01") Ignored;
  (* a whole DT1 with another maker's number *)
  let other_maker = Bytes.of_string (dt1 (address system 22) [ 60 ]) in
  Bytes.set other_maker 0 '\x40';
  outcome "not Roland" (Mem.sysex m (Bytes.to_string other_maker)) Ignored;
  outcome "D-50" (Mem.sysex m "\x41\x10\x14\x12\x10\x00\x16\x3C\x1E") Ignored;
  outcome "header only" (Mem.sysex m "\x41\x10\x16\x12") Ignored;
  outcome "checksum only" (Mem.sysex m "\x41\x10\x16\x12\x00") Ignored;
  outcome "RQ1" (send ~command:0x11 m (address system 22) [ 0; 0; 1 ]) (Other_command 0x11);
  (* bytes of 80h or more are not MIDI data *)
  let high = Bytes.of_string (dt1 (address system 22) [ 60 ]) in
  Bytes.set high (Bytes.length high - 1) (Char.chr (Char.code (Bytes.get high (Bytes.length high - 1)) + 0x80));
  outcome "checksum byte above 7Fh" (Mem.sysex m (Bytes.to_string high)) Ignored;
  outcome "address FFh" (Mem.sysex m "\x41\x10\x16\x12\xFF\x00\x00\x01") Ignored;
  checki "nothing written" (peek m (address system 22)) 50;
  (* above the maximum: lowered to it *)
  outcome "volume 127" (send m (address system 22) [ 127 ]) (written []);
  checki "volume lowered" (peek m (address system 22)) 100;
  ignore (send m (address system 1) [ 9; 9; 9 ]);
  checkl "reverb lowered" (peeks m (address system 1) 3) [ 3; 7; 7 ];
  (* a cell whose maximum is 0 keeps its value *)
  ignore (send m (address patch_temp 7) [ 5 ]);
  checki "unused patch cell" (peek m (address patch_temp 7)) 0;
  ignore (send m (address patch_temp 11) [ 5 ]);
  checki "unused cell keeps 127" (peek m (address patch_temp 11)) 127;
  ignore (send m (address timbre_memory 246) [ 5; 5 ]);
  checkl "timbre padding" (peeks m (address timbre_memory 246) 2) [ 0; 0 ];
  (* address bytes only *)
  outcome "no data" (send m (address system 22) []) (written []);
  outcome "two address bytes" (Mem.sysex m "\x41\x10\x16\x12\x10\x00\x70") (written []);
  outcome "display" (send m 0x200000 [ 72; 69; 76; 76; 79 ]) (written ~dropped:5 []);
  outcome "no area" (send m 0x060000 [ 1; 2; 3 ]) (written ~dropped:3 [])

let test_areas () =
  let m = fresh () in
  (* a write that starts on a part's fine tune keeps that part's timbre *)
  outcome "fine tune" (send m (address patch_temp 3) [ 60 ]) (written []);
  outcome "key shift" (send m (address patch_temp 2) [ 30 ]) (written [ Timbre_reloaded 0 ]);
  outcome "into part 2" (send m (address patch_temp 3) (List.init 16 (fun _ -> 1))) (written [ Timbre_reloaded 1 ]);
  checkl "part 2 head" (peeks m (address patch_temp 16) 3) [ 1; 1; 1 ];
  checkl "part 2 timbre" (peeks m (address timbre_temp 246) 246) (timbre_bytes 65);
  (* a new timbre number reloads timbre temp *)
  outcome "timbre" (send m patch_temp [ 1; 5 ]) (written [ Timbre_reloaded 0 ]);
  checkl "part 1 timbre" (peeks m timbre_temp 246) (timbre_bytes 69);
  (* the rhythm part has no timbre temp *)
  outcome "rhythm part" (send m (address patch_temp 128) [ 1; 1 ]) (written []);
  (* patch temp runs on into rhythm setup *)
  outcome "into rhythm setup" (send m (address patch_temp 142) [ 9; 9; 50; 60; 70; 1 ]) (written []);
  checkl "rhythm part tail" (peeks m (address patch_temp 142) 2) [ 0; 0 ];
  checkl "key 24" (peeks m rhythm_temp 4) [ 50; 60; 14; 1 ];
  (* past the end of timbre temp *)
  outcome "past timbre temp" (send m (address timbre_temp ((8 * 246) - 2)) [ 1; 2; 3; 4 ]) (written ~dropped:2 []);
  checkl "timbre temp end" (peeks m (address timbre_temp ((8 * 246) - 2)) 2) [ 1; 2 ];
  (* every part's channel *)
  let all = List.init 23 (fun i -> if i >= 13 && i <= 21 then 16 else 0) in
  outcome "whole system"
    (send m system all)
    (written (List.init 9 (fun p -> Mem.Assignment_touched p)));
  checkl "all off" (Mem.parts_of_channel m 1) [];
  outcome "parts 8 and rhythm"
    (send m (address system 20) [ 3; 3; 77 ])
    (written [ Assignment_touched 7; Assignment_touched 8 ]);
  checkl "channel 4" (Mem.parts_of_channel m 3) [ 7; 8 ];
  outcome "master volume only" (send m (address system 22) [ 90 ]) (written []);
  (* timbre memory and a patch that points at it *)
  ignore (send m timbre_memory [ 65; 66; 67 ]);
  checkl "timbre memory" (peeks m timbre_memory 3) [ 65; 66; 67 ];
  ignore (send m patches [ 2; 0 ]);
  outcome "patch to bank M" (send m (address patch_temp (16 * 3)) [ 2; 0 ]) (written [ Timbre_reloaded 3 ]);
  checkl "part 4 on bank M" (peeks m (address timbre_temp (3 * 246)) 3) [ 65; 66; 67 ];
  checks "program on bank M" (String.concat "; " (List.map show_change (Mem.program m ~part:5 0))) "reloaded 5";
  checkl "part 6 on bank M" (peeks m (address timbre_temp (5 * 246)) 3) [ 65; 66; 67 ]

let test_channels () =
  (* device 01h is MIDI channel 2: part 1 *)
  let m = fresh () in
  outcome "channel level" (send ~device:1 m 0x000008 [ 33 ]) (written []);
  checki "part 1 level" (peek m (address patch_temp 8)) 33;
  outcome "channel timbre" (send ~device:1 m 0x000000 [ 1; 5 ]) (written [ Timbre_reloaded 0 ]);
  outcome "part 2 to channel 2" (send m (address system 14) [ 1 ]) (written [ Assignment_touched 1 ]);
  checkl "channel 2 parts" (Mem.parts_of_channel m 1) [ 0; 1 ];
  outcome "both parts" (send ~device:1 m 0x000000 [ 0; 7 ]) (written [ Timbre_reloaded 0; Timbre_reloaded 1 ]);
  checkl "part 1 and 2 timbre" [ peek m (address patch_temp 1); peek m (address patch_temp 17) ] [ 7; 7 ];
  outcome "channel timbre temp" (send ~device:1 m 0x020000 [ 80; 81 ]) (written []);
  checkl "both timbre temps" [ peek m timbre_temp; peek m (address timbre_temp 246) ] [ 80; 80 ];
  (* channel 10, the rhythm part: Munt writes at part 1's place *)
  let m = fresh () in
  ignore (send ~device:9 m 0x000008 [ 44 ]);
  checkl "rhythm channel" [ peek m (address patch_temp 8); peek m (address patch_temp (128 + 8)) ] [ 44; 80 ];
  outcome "rhythm setup" (send ~device:9 m 0x010004 [ 70; 90; 7; 0 ]) (written []);
  checkl "key 25" (peeks m (address rhythm_temp 4) 4) [ 70; 90; 7; 0 ];
  (* rhythm setup is one area, written once however many parts the
     channel plays: two bytes run past its end once *)
  ignore (send m (address system 14) [ 1 ]);
  outcome "rhythm setup on two parts"
    (send ~device:1 m (address 0x010000 338) [ 1; 2; 3; 4 ])
    (written ~dropped:2 []);
  (* pan 1, reverb 2 lowered to 1 *)
  checkl "key 108" (peeks m (address rhythm_temp 338) 2) [ 1; 1 ];
  (* a channel with no part: also part 1's place *)
  let m = fresh () in
  ignore (send ~device:0 m 0x000008 [ 55 ]);
  checki "no part" (peek m (address patch_temp 8)) 55;
  outcome "channel past timbre temp" (send ~device:1 m 0x030000 [ 1; 2 ]) (written ~dropped:2 []);
  checki "nothing there" (peek m patch_temp) 0

let test_tune () =
  let m = fresh () in
  ignore (send m system [ 0x4A ]);
  checki "4Ah" (Mem.master_tune m) 26;
  ignore (send m system [ 0 ]);
  checki "0" (Mem.master_tune m) (-171);
  ignore (send m system [ 1 ]);
  checki "1 rounds down" (Mem.master_tune m) (-169);
  ignore (send m system [ 127 ]);
  checki "127" (Mem.master_tune m) 168;
  ignore (send m (address system 1) [ 1 ]);
  checki "reverb leaves it" (Mem.master_tune m) 168;
  Mem.reset m;
  checki "reset" (Mem.master_tune m) 0;
  checki "cell after reset" (peek m system) 0x4A;
  ignore (send m (address system 1) [ 1 ]);
  checki "reverb after reset leaves it" (Mem.master_tune m) 0

let dump m =
  List.concat_map
    (fun (base, n) -> peeks m base n)
    [ (patch_temp, 144); (rhythm_temp, 340); (timbre_temp, 1968); (patches, 1024); (timbre_memory, 64 * 256); (system, 23) ]

let test_reset () =
  let power = dump (fresh ()) in
  let m = fresh () in
  let scribble () =
    ignore (send m system (List.init 23 (fun i -> i)));
    ignore (send m timbre_memory (List.init 100 (fun i -> i)));
    ignore (send m patch_temp (List.init 40 (fun _ -> 3)));
    ignore (send m (address patches 80) [ 1; 2; 3 ]);
    ignore (send m rhythm_temp [ 5; 5; 5; 0 ]);
    ignore (Mem.program m ~part:2 99)
  in
  scribble ();
  check "scribbled" (dump m <> power);
  outcome "all reset" (send m 0x7F0000 []) Reset;
  check "power-on again" (dump m = power);
  scribble ();
  let scribbled = dump m in
  outcome "all reset, bad checksum" (send ~spoil:1 m 0x7F0000 []) Bad_checksum;
  check "bad checksum resets nothing" (dump m = scribbled);
  outcome "one address byte" (Mem.sysex m (message [ 0x7F ])) Reset;
  check "power-on after one byte" (dump m = power);
  scribble ();
  outcome "device-relative" (send ~device:3 m 0x7F1234 [ 1 ]) Reset;
  check "power-on after channel reset" (dump m = power)

let test_program () =
  let m = fresh () in
  checkl "program 70" (List.map (function Mem.Timbre_reloaded p -> p | Assignment_touched _ -> -1) (Mem.program m ~part:0 70)) [ 0 ];
  checkl "patch from patch 70" (peeks m patch_temp 10) [ 1; 6; 24; 50; 12; 0; 1; 0; 80; 7 ];
  checkl "timbre 70" (peeks m timbre_temp 246) (timbre_bytes 70);
  check "rhythm part" (Mem.program m ~part:8 5 = []);
  checki "rhythm unchanged" (peek m (address patch_temp 129)) 0;
  ignore (send m (address patches 8) [ 0; 9; 30 ]);
  ignore (Mem.program m ~part:2 1);
  checkl "patch 1 written" (peeks m (address patch_temp 32) 3) [ 0; 9; 30 ];
  checkl "timbre 9" (peeks m (address timbre_temp (2 * 246)) 246) (timbre_bytes 9)

let run () =
  test_power_on ();
  test_messages ();
  test_areas ();
  test_channels ();
  test_tune ();
  test_reset ();
  test_program ()
