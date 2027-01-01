(* The keyboard path a PC/AT has: a key's make and break bytes in port
   0x60, IRQ1 for each through the 8259 to INT 9, and the BIOS INT 9
   putting the key's word in the ring. Programs small enough to know
   exactly, assembled by hand; offsets are from 0x100. *)

let failed = ref 0

let check name cond =
  if not cond then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

let machine image =
  let m = Dos_machine.create () in
  Dos_machine.load_com m image;
  m

let run m n = ignore (Dos_machine.run_until m ~max_steps:n ~stop:(fun _ -> false))
let run_to m n stop = Dos_machine.run_until m ~max_steps:n ~stop

let code_byte m off = Dos_state.rd8 m ((m.Dos_state.psp_seg lsl 4) + off)

let pc_hz = Dos_ports.speed_hz Dos_ports.pc_speed
let hold = pc_hz / 10
let byte_time = pc_hz / 1000

(* Enough steps for a key to go down and up while the program spins on
   "jmp $" (15 cycles a step): 100 ms is about 32,000 of them. *)
let tap_steps = 200_000

(* A: hook INT 9, keep every byte port 0x60 gives in a list, EOI, IRET.
   It never chains: the BIOS never sees a key. *)
let count_off = 0x124
let seen_off = 0x126

let recorder =
  String.concat ""
    [ "\xb8\x09\x25";             (* 0x100 mov ax,2509h *)
      "\xba\x0a\x01";             (* 0x103 mov dx,010Ah *)
      "\xcd\x21";                 (* 0x106 int 21h *)
      "\xeb\xfe";                 (* 0x108 jmp $ *)
      "\x50";                     (* 0x10a push ax *)
      "\x53";                     (* 0x10b push bx *)
      "\xe4\x60";                 (* 0x10c in al,60h *)
      "\x2e\x8b\x1e\x24\x01";     (* 0x10e mov bx,cs:[0124h] *)
      "\x2e\x88\x87\x26\x01";     (* 0x113 mov cs:[bx+0126h],al *)
      "\x2e\xff\x06\x24\x01";     (* 0x118 inc word cs:[0124h] *)
      "\xb0\x20";                 (* 0x11d mov al,20h *)
      "\xe6\x20";                 (* 0x11f out 20h,al *)
      "\x5b";                     (* 0x121 pop bx *)
      "\x58";                     (* 0x122 pop ax *)
      "\xcf";                     (* 0x123 iret *)
      String.make 18 '\000' ]     (* 0x124 count, 0x126 bytes *)

let seen m = List.init (code_byte m count_off) (fun i -> code_byte m (seen_off + i))
let installed m = run m 10

let test_hook_sees_make_then_break () =
  let m = machine recorder in
  installed m;
  let pressed_at = Cpu86.cycles (Dos_machine.cpu_of m) in
  Dos_machine.push_key m 0x1E61;
  let r = run_to m tap_steps (fun m -> code_byte m count_off = 1) in
  check "the make code arrives at once" (r.stop_reason = Dos_machine.Stop_requested);
  check "the make code is the scan code" (seen m = [ 0x1E ]);
  check "the controller handed the key over" (not (Dos_machine.key_unread m));
  let r = run_to m tap_steps (fun m -> code_byte m count_off = 2) in
  let released_at = Cpu86.cycles (Dos_machine.cpu_of m) in
  check "the break code follows" (r.stop_reason = Dos_machine.Stop_requested);
  check "make, then break" (seen m = [ 0x1E; 0x9E ]);
  check "the key stays down 100 ms"
    (released_at - pressed_at >= hold && released_at - pressed_at < hold + byte_time);
  run m tap_steps;
  check "nothing more comes" (seen m = [ 0x1E; 0x9E ]);
  check "a hook that does not chain keeps the key from the BIOS"
    (not (Dos_state.key_pending m))

let test_rollover () =
  let m = machine recorder in
  installed m;
  Dos_machine.push_key m 0x1E61;
  Dos_machine.push_key m 0x3062;
  ignore (run_to m tap_steps (fun m -> code_byte m count_off = 1));
  let first = Cpu86.cycles (Dos_machine.cpu_of m) in
  ignore (run_to m tap_steps (fun m -> code_byte m count_off = 2));
  check "the next byte waits the 1 ms a keyboard takes to send one"
    (Cpu86.cycles (Dos_machine.cpu_of m) - first >= byte_time);
  run m tap_steps;
  check "two keys pressed together: both makes, then both breaks"
    (seen m = [ 0x1E; 0x30; 0x9E; 0xB0 ])

let test_upper_case_is_shifted () =
  let m = machine recorder in
  installed m;
  Dos_machine.push_key m 0x1E41;
  run m tap_steps;
  check "shift down, A down, A up, shift up" (seen m = [ 0x2A; 0x1E; 0x9E; 0xAA ])

(* The bytes a hook sees for each word: the key the BIOS table names,
   wrapped in the modifier that gives the word. *)
let test_modifiers_from_the_table () =
  List.iter
    (fun (name, word, want) ->
      let m = machine recorder in
      installed m;
      Dos_machine.push_key m word;
      run m tap_steps;
      check name (seen m = want))
    [ ("! is shift-1", 0x0221, [ 0x2A; 0x02; 0x82; 0xAA ]);
      ("alt-X", 0x2D00, [ 0x38; 0x2D; 0xAD; 0xB8 ]);
      ("ctrl-C", 0x2E03, [ 0x1D; 0x2E; 0xAE; 0x9D ]);
      ("alt-1 is the 1 key, not 78h", 0x7800, [ 0x38; 0x02; 0x82; 0xB8 ]);
      ("shift-F1 is the F1 key", 0x5400, [ 0x2A; 0x3B; 0xBB; 0xAA ]);
      ("back-tab is shift-tab", 0x0F00, [ 0x2A; 0x0F; 0x8F; 0xAA ]);
      ("space is the same word every way: alone", 0x3920, [ 0x39; 0xB9 ]);
      ("Enter alone", 0x1C0D, [ 0x1C; 0x9C ]);
      ("a word no key gives: its high byte", 0x48E0, [ 0x48; 0xC8 ]) ]

let test_keymap () =
  let is word scan held =
    Dos_keymap.of_word word = Some { Dos_keymap.scan; held }
  in
  check "keymap: a" (is 0x1E61 0x1E None);
  check "keymap: A" (is 0x1E41 0x1E (Some Dos_keymap.Shift));
  check "keymap: ctrl-2 is 0300h" (is 0x0300 0x03 (Some Dos_keymap.Ctrl));
  check "keymap: Esc alone" (is 0x011B 0x01 None);
  check "keymap: gray up is not in the table" (Dos_keymap.of_word 0x48E0 = None);
  check "keymap: 2Ah is shift down"
    (Dos_keymap.modifier_of_code 0x2A = Some (Dos_keymap.Shift, Dos_keymap.Down));
  check "keymap: B8h is alt up"
    (Dos_keymap.modifier_of_code 0xB8 = Some (Dos_keymap.Alt, Dos_keymap.Up));
  check "keymap: 1Eh is no modifier" (Dos_keymap.modifier_of_code 0x1E = None)

(* Keys that stay down: [Dos_machine.hold_keys] names the keys down from now. *)
let run_ms m ms =
  let until = Cpu86.cycles (Dos_machine.cpu_of m) + (Dos_machine.cpu_hz m / 1000 * ms) in
  ignore
    (run_to m max_int (fun m -> Cpu86.cycles (Dos_machine.cpu_of m) >= until))

let key word = Dos_keymap.Key word
let a = key 0x1E61
let b = key 0x3062
let right_word = 0x4D00
let right = key right_word
let space = key 0x3920

let test_a_held_key_stays_down () =
  let m = machine recorder in
  installed m;
  for _ = 1 to 10 do
    Dos_machine.hold_keys m [ a ];
    run_ms m 40
  done;
  check "held for 400 ms in ten runs: one make and no break" (seen m = [ 0x1E ]);
  check "a key the program has read is not unread while it is down"
    (not (Dos_machine.key_unread m));
  Dos_machine.hold_keys m [];
  run_ms m 1000;
  check "let go: the break, and nothing after it" (seen m = [ 0x1E; 0x9E ])

let test_a_held_key_repeats () =
  let m = machine recorder in
  installed m;
  Dos_machine.hold_keys m [ a ];
  run_ms m 480;
  check "no repeat before half a second" (seen m = [ 0x1E ]);
  run_ms m 520;
  check "six repeats by the end of the second, 10.9 a second"
    (seen m = List.init 7 (fun _ -> 0x1E));
  Dos_machine.hold_keys m [];
  run_ms m 1000;
  check "the repeat ends when the key goes up" (seen m = List.init 7 (fun _ -> 0x1E) @ [ 0x9E ])

let test_keys_change_while_one_is_down () =
  let m = machine recorder in
  installed m;
  List.iter
    (fun down -> Dos_machine.hold_keys m down; run_ms m 50)
    [ [ right ]; [ right; space ]; [ space ]; [] ];
  check "run, jump, land: each key goes down and up once" (seen m = [ 0x4D; 0x39; 0xCD; 0xB9 ])

let test_only_the_last_key_repeats () =
  let m = machine recorder in
  installed m;
  Dos_machine.hold_keys m [ a; b ];
  run_ms m 600;
  check "two keys down at once: the later one repeats" (seen m = [ 0x1E; 0x30; 0x30; 0x30 ]);
  Dos_machine.hold_keys m [ a ];
  run_ms m 1000;
  check "after it goes up the earlier one does not take over"
    (seen m = [ 0x1E; 0x30; 0x30; 0x30; 0xB0 ])

let test_held_keys_share_shift () =
  let m = machine recorder in
  installed m;
  List.iter
    (fun down -> Dos_machine.hold_keys m down; run_ms m 50)
    [ [ key 0x1E41 ]; [ key 0x1E41; key 0x3042 ]; [ key 0x3042 ]; [] ];
  check "shift stays down until the last key that needs it goes up"
    (seen m = [ 0x2A; 0x1E; 0x30; 0x9E; 0xB0; 0xAA ])

(* Shift by itself, as a game that grabs a ledge with it reads it. *)
let test_a_modifier_is_held_by_itself () =
  let m = machine recorder in
  installed m;
  let finger name =
    match Dos_machine.finger_of_string name with
    | Ok finger -> finger
    | Error message -> failwith message
  in
  List.iter
    (fun down -> Dos_machine.hold_keys m (List.map finger down); run_ms m 50)
    [ [ "shift" ]; [ "shift"; "right" ]; [ "Shift"; "A" ]; [ "shift" ]; [] ];
  check "shift goes down once and up once around the keys pressed with it"
    (seen m = [ 0x2A; 0x4D; 0xCD; 0x1E; 0x9E; 0xAA ]);
  check "ctrl and alt have names too"
    (finger "ctrl" = Dos_keymap.Modifier Dos_keymap.Ctrl
     && finger "alt" = Dos_keymap.Modifier Dos_keymap.Alt);
  check "a modifier is no key to type" (Result.is_error (Dos_machine.key_of_string "shift"));
  check "an unknown name is refused" (Result.is_error (Dos_machine.finger_of_string "hyper"))

let test_hold_after_a_tap () =
  let m = machine recorder in
  installed m;
  Dos_machine.push_key m 0x1E61;
  run_ms m 50;
  Dos_machine.hold_keys m [ a ];
  run_ms m 300;
  check "a key tapped and then held goes up, and down to stay" (seen m = [ 0x1E; 0x9E; 0x1E ])

let test_bios_reads_a_held_key_again () =
  let m = machine "\xeb\xfe" (* jmp $ *) in
  Dos_machine.hold_keys m [ right ];
  run_ms m 1000;
  Dos_machine.hold_keys m [];
  run_ms m 1000;
  let rec words () =
    if Dos_state.key_pending m then
      let word = Dos_state.pop_key m in
      word :: words ()
    else []
  in
  check "INT 16h gets the key and its six repeats" (words () = List.init 7 (fun _ -> right_word))

let test_watches_keys () =
  let m = machine recorder in
  check "before the program runs the BIOS has the keyboard" (not (Dos_machine.watches_keys m));
  installed m;
  check "a program with its own INT 9 reads the keys itself" (Dos_machine.watches_keys m)

(* Every printable ASCII character has a key, and the word it gives is one
   the BIOS table gives for that key: the key's own scan code, the
   character's ASCII, and shift held when the table says so. Before, only
   letters and digits had a key, so a terminal player could not type "." or
   ":" at all. *)
let test_every_printable_character_has_its_key () =
  for code = 0x20 to 0x7E do
    let c = Char.chr code in
    let name = Printf.sprintf "key for %C" c in
    match Dos_machine.key_of_string (String.make 1 c) with
    | Error _ -> check (name ^ ": exists") false
    | Ok word ->
      check (name ^ ": ASCII") (word land 0xFF = code);
      (match Dos_keymap.of_word word with
       | None -> check (name ^ ": the BIOS table gives this word") false
       | Some k -> check (name ^ ": scan code is the key's") (k.Dos_keymap.scan = word lsr 8))
  done;
  let word c = Dos_machine.key_of_string (String.make 1 c) in
  check "key: ':' is shift of 27h" (word ':' = Ok 0x273A);
  check "key: ';' is 27h" (word ';' = Ok 0x273B);
  check "key: backslash is 2Bh" (word '\\' = Ok 0x2B5C);
  check "key: '.' is 34h" (word '.' = Ok 0x342E);
  check "key: '?' is shift of 35h" (word '?' = Ok 0x353F);
  check "key: '-' is 0Ch" (word '-' = Ok 0x0C2D);
  check "key: a character with no key is refused" (Result.is_error (word '\xe9'))

(* B: the same hook, but it chains to the vector it found, as most do; the
   program then reads the key with INT 16h AH=00 and exits. *)
let chained_result_off = 0x13f
let chained_count_off = 0x141
let chained_seen_off = 0x143

let chainer =
  String.concat ""
    [ "\xb8\x09\x35";             (* 0x100 mov ax,3509h *)
      "\xcd\x21";                 (* 0x103 int 21h -> es:bx *)
      "\x89\x1e\x3b\x01";         (* 0x105 mov [013Bh],bx *)
      "\x8c\x06\x3d\x01";         (* 0x109 mov [013Dh],es *)
      "\xb8\x09\x25";             (* 0x10d mov ax,2509h *)
      "\xba\x21\x01";             (* 0x110 mov dx,0121h *)
      "\xcd\x21";                 (* 0x113 int 21h *)
      "\xb4\x00";                 (* 0x115 mov ah,0 *)
      "\xcd\x16";                 (* 0x117 int 16h *)
      "\xa3\x3f\x01";             (* 0x119 mov [013Fh],ax *)
      "\xb8\x00\x4c";             (* 0x11c mov ax,4C00h *)
      "\xcd\x21";                 (* 0x11f int 21h *)
      "\x50";                     (* 0x121 push ax *)
      "\x53";                     (* 0x122 push bx *)
      "\xe4\x60";                 (* 0x123 in al,60h *)
      "\x2e\x8b\x1e\x41\x01";     (* 0x125 mov bx,cs:[0141h] *)
      "\x2e\x88\x87\x43\x01";     (* 0x12a mov cs:[bx+0143h],al *)
      "\x2e\xff\x06\x41\x01";     (* 0x12f inc word cs:[0141h] *)
      "\x5b";                     (* 0x134 pop bx *)
      "\x58";                     (* 0x135 pop ax *)
      "\x2e\xff\x2e\x3b\x01";     (* 0x136 jmp far cs:[013Bh] *)
      String.make 24 '\000' ]     (* 0x13b old vector, 0x13f AX, 0x141 count, 0x143 bytes *)

let test_hook_chains_to_bios () =
  let m = machine chainer in
  run m 100;
  check "the program waits for a key" (not (Dos_machine.exited m));
  Dos_machine.push_key m 0x1E61;
  run m tap_steps;
  check "the program read a key and exited" (Dos_machine.exited m);
  check "the hook saw the make code first" (code_byte m chained_seen_off = 0x1E);
  check "INT 16h answers the word the host pressed"
    (code_byte m chained_result_off = 0x61 && code_byte m (chained_result_off + 1) = 0x1E);
  check "the hook ran once per byte it saw" (code_byte m chained_count_off >= 1)

(* C: no hook. The BIOS INT 9 keeps the shift state in 0040:0017. *)
let spin = "\xeb\xfe"
let bda_shift = 0x417
let left_shift = 0x02

let test_bios_shift_state () =
  let m = machine spin in
  Dos_machine.push_key m 0x1E41;
  let r = run_to m tap_steps (fun m -> Dos_state.key_pending m) in
  check "the BIOS put the key in the ring" (r.stop_reason = Dos_machine.Stop_requested);
  check "the ring holds the word pressed" (Dos_state.peek_key m = 0x1E41);
  check "shift is down while A is" (Dos_state.rd8 m bda_shift land left_shift <> 0);
  run m tap_steps;
  check "shift is up after" (Dos_state.rd8 m bda_shift land left_shift = 0);
  check "the key is still in the ring for the program" (Dos_state.peek_key m = 0x1E41)

(* The BIOS keeps ctrl and alt too: 0040:0017 bit2/bit3 and the left-key
   bits 0040:0018 bit0/bit1. *)
let test_bios_ctrl_alt_state () =
  List.iter
    (fun (name, word, flags, left) ->
      let m = machine spin in
      Dos_machine.push_key m word;
      ignore (run_to m tap_steps (fun m -> Dos_state.key_pending m));
      check (name ^ ": the ring holds the word") (Dos_state.peek_key m = word);
      check (name ^ ": 0417h while held") (Dos_state.rd8 m bda_shift land flags = flags);
      check (name ^ ": 0418h while held") (Dos_state.rd8 m 0x418 land left = left);
      run m tap_steps;
      check (name ^ ": 0417h after") (Dos_state.rd8 m bda_shift land flags = 0);
      check (name ^ ": 0418h after") (Dos_state.rd8 m 0x418 land left = 0))
    [ ("alt-X", 0x2D00, 0x08, 0x02); ("ctrl-C", 0x2E03, 0x04, 0x01) ]

(* D: IRQ1 masked; the program polls port 0x64 bit 0, then reads 0x60. *)
let polled_off = 0x116

let poller =
  String.concat ""
    [ "\xe4\x21";                 (* 0x100 in al,21h *)
      "\x0c\x02";                 (* 0x102 or al,2 *)
      "\xe6\x21";                 (* 0x104 out 21h,al ; mask IRQ1 *)
      "\xe4\x64";                 (* 0x106 in al,64h *)
      "\xa8\x01";                 (* 0x108 test al,1 *)
      "\x74\xfa";                 (* 0x10a jz 0106h *)
      "\xe4\x60";                 (* 0x10c in al,60h *)
      "\xa2\x16\x01";             (* 0x10e mov [0116h],al *)
      "\xb8\x00\x4c";             (* 0x111 mov ax,4C00h *)
      "\xcd\x21";                 (* 0x114 int 21h *)
      "\x00" ]                    (* 0x116 the byte *)

let test_polling_with_irq1_masked () =
  let m = machine poller in
  run m 100;
  check "the program polls an empty controller" (not (Dos_machine.exited m));
  Dos_machine.push_key m 0x1E61;
  run m tap_steps;
  check "the poll found the make code" (Dos_machine.exited m && code_byte m polled_off = 0x1E);
  check "a masked IRQ1 never reached the BIOS" (not (Dos_state.key_pending m))

(* E: the controller itself. *)
let test_pic () =
  let open Dos_pic in
  let p = create () in
  raise_irq p Keyboard;
  raise_irq p Timer;
  check "the timer comes first" (next p = Some Timer);
  acknowledge p Timer;
  check "a line in service shadows the lines below it" (next p = None);
  write_command p Master 0x0B;
  check "OCW3 reads ISR" (read_command p Master = 0x01);
  write_command p Master 0x0A;
  check "OCW3 reads IRR" (read_command p Master = 0x02);
  write_command p Master 0x20;
  check "a non-specific EOI" (next p = Some Keyboard);
  acknowledge p Keyboard;
  raise_irq p Timer;
  check "the timer preempts a keyboard handler" (next p = Some Timer);
  write_mask p Master 0x01;
  check "the mask hides a line" (next p = None);
  check "the mask reads back" (read_mask p Master = 0x01);
  write_command p Master 0x61;
  write_command p Master 0x0B;
  check "a specific EOI on IRQ1" (read_command p Master = 0x00);
  write_command p Master 0x11;
  check "an ICW1 changes nothing" (read_mask p Master = 0x01 && read_command p Master = 0x00)

(* F: a snapshot taken while bytes are still in the controller. *)
let save m = match Dos_snapshot.save m with
  | Ok s -> s | Error e -> failwith (Dos_snapshot.save_error_to_string e)
let restore s = match Dos_snapshot.restore s with
  | Ok m -> m | Error e -> failwith (Dos_snapshot.error_to_string e)

let test_snapshot_mid_key () =
  let m = machine spin in
  Dos_machine.push_key m 0x1E61;
  Dos_machine.push_key m 0x3062;
  run m 50;
  check "a key is still in the controller" (Dos_machine.key_unread m);
  let resumed = restore (save m) in
  List.iter (fun current -> run current tap_steps) [ m; resumed ];
  check "both machines got both keys"
    (List.for_all (fun c -> Dos_state.pop_key c = 0x1E61 && Dos_state.pop_key c = 0x3062)
       [ m; resumed ]);
  check "the restored machine ran the same" (save m = save resumed)

let test_snapshot_with_a_key_down () =
  let m = machine recorder in
  installed m;
  Dos_machine.hold_keys m [ a ];
  run_ms m 100;
  let resumed = restore (save m) in
  List.iter
    (fun current ->
      Dos_machine.hold_keys current [ a ];
      run_ms current 500;
      Dos_machine.hold_keys current [];
      run_ms current 100)
    [ m; resumed ];
  check "the key was still down after the restore"
    (seen resumed = [ 0x1E; 0x1E; 0x1E; 0x9E ]);
  check "and the restored machine ran the same" (save m = save resumed)

(* G: commands to the controller (port 0x64) and the keyboard (port 0x60),
   as QEMU's 8042 and PS/2 keyboard answer them. [clock] is the cycle
   now; [answers] reads what comes, a byte time apart, until nothing does,
   and moves the clock on. *)
let clock = ref 0

let answers k =
  let rec go acc =
    ignore (Dos_kbc.latch k ~hz:pc_hz ~now:!clock);
    if Dos_kbc.status k land 1 = 1 then begin
      let b = Dos_kbc.read_data k ~hz:pc_hz ~now:!clock in
      clock := !clock + byte_time;
      go (b :: acc)
    end
    else List.rev acc
  in
  let got = go [] in
  clock := !clock + byte_time;
  got

let show l = String.concat " " (List.map (Printf.sprintf "%02X") l)

let check_answers name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got [%s] want [%s]\n%!" name (show got) (show want)
  end

let test_controller_commands () =
  let k = Dos_kbc.create () in
  let cmd v = Dos_kbc.write_command k ~hz:pc_hz v and data v = Dos_kbc.write_data k ~hz:pc_hz ~now:!clock v in
  cmd 0x20;
  check_answers "20h reads the command byte SeaBIOS leaves" (answers k) [ 0x61 ];
  cmd 0x60; data 0x45;
  cmd 0x20;
  check_answers "60h writes it" (answers k) [ 0x45 ];
  cmd 0xAA;
  check_answers "AAh self test" (answers k) [ 0x55 ];
  cmd 0xAB;
  check_answers "ABh keyboard interface test" (answers k) [ 0x00 ];
  cmd 0xD1; data 0xDF;
  cmd 0xD0;
  check_answers "the A20 bit reads 0 whatever D1h wrote" (answers k) [ 0xDD ];
  cmd 0xD2; data 0x99;
  check_answers "D2h puts a byte in port 0x60" (answers k) [ 0x99 ];
  cmd 0xA7;
  check "A7h sets the aux disable bit" (Dos_kbc.command_byte k land 0x20 <> 0);
  cmd 0xD4; data 0xF2;
  check_answers "D4h takes its byte and no aux device answers" (answers k) []

let test_keyboard_commands () =
  let k = Dos_kbc.create () in
  let data v = Dos_kbc.write_data k ~hz:pc_hz ~now:!clock v in
  data 0xED;
  check_answers "EDh is acknowledged" (answers k) [ 0xFA ];
  data 0x05;
  check_answers "and so is its byte" (answers k) [ 0xFA ];
  check "the LEDs are set" (Dos_kbc.leds k = 0x05);
  data 0xED; data 0xFF;
  ignore (answers k);
  check "only bits 0-2 of the LED byte are LEDs" (Dos_kbc.leds k = 0x07);
  data 0xEE;
  Dos_kbc.write_command k ~hz:pc_hz 0x20;
  check_answers "the controller's answer comes before the keyboard's" (answers k) [ 0x61; 0xEE ];
  data 0xF2;
  check_answers "F2h through translation" (answers k) [ 0xFA; 0xAB; 0x41 ];
  data 0xF0; data 0x00;
  check_answers "F0h 00h reports set 2 as translated; the unread FAh of F0h is dropped"
    (answers k) [ 0xFA; 0x41 ];
  data 0xEE;
  check_answers "EEh echoes" (answers k) [ 0xEE ];
  data 0x99;
  check_answers "an unknown byte draws a resend" (answers k) [ 0xFE ];
  Dos_kbc.write_command k ~hz:pc_hz 0x60; data 0x21;
  data 0xF2;
  check_answers "F2h with translation off" (answers k) [ 0xFA; 0xAB; 0x83 ];
  (* replies before keys, and a reset drops the keys not sent *)
  let k = Dos_kbc.create () in
  Dos_kbc.press k ~hz:pc_hz ~now:!clock 0x1E61;
  Dos_kbc.write_data k ~hz:pc_hz ~now:!clock 0xED;
  check_answers "the answer comes before the pressed key" (answers k) [ 0xFA; 0x1E ];
  Dos_kbc.write_data k ~hz:pc_hz ~now:!clock 0x02;
  check_answers "the LED byte after the key" (answers k) [ 0xFA ];
  Dos_kbc.press k ~hz:pc_hz ~now:!clock 0x3062;
  Dos_kbc.write_data k ~hz:pc_hz ~now:!clock 0xFF;
  check_answers "FFh answers FAh AAh and drops the queued keys" (answers k) [ 0xFA; 0xAA ];
  check "nothing of the keys is left" (not (Dos_kbc.holds_key k ~now:!clock));
  Dos_kbc.write_data k ~hz:pc_hz ~now:!clock 0xF5;
  ignore (answers k);
  Dos_kbc.press k ~hz:pc_hz ~now:!clock 0x1E61;
  check "a key pressed while scanning is off sends nothing" (not (Dos_kbc.holds_key k ~now:!clock));
  Dos_kbc.write_data k ~hz:pc_hz ~now:!clock 0xF4;
  ignore (answers k);
  Dos_kbc.press k ~hz:pc_hz ~now:!clock 0x1E61;
  check "F4h turns scanning on again" (Dos_kbc.holds_key k ~now:!clock);
  (* ADh holds the keys back; AEh lets them through *)
  let k = Dos_kbc.create () in
  Dos_kbc.write_command k ~hz:pc_hz 0xAD;
  Dos_kbc.press k ~hz:pc_hz ~now:!clock 0x1E61;
  check_answers "a disabled keyboard sends nothing" (answers k) [];
  Dos_kbc.write_command k ~hz:pc_hz 0xAE;
  check_answers "enabled, its key comes" (answers k) [ 0x1E ];
  let k = Dos_kbc.create () in
  Dos_kbc.write_command k ~hz:pc_hz 0xAD;
  Dos_kbc.press k ~hz:pc_hz ~now:!clock 0x1E61;
  Dos_kbc.write_data k ~hz:pc_hz ~now:!clock 0xF4;
  check_answers "a byte for the keyboard enables it again" (answers k) [ 0xFA; 0x1E ];
  (* bit 0 of the command byte gates IRQ1, not the byte *)
  let k = Dos_kbc.create () in
  Dos_kbc.write_command k ~hz:pc_hz 0x60; Dos_kbc.write_data k ~hz:pc_hz ~now:!clock 0x60;
  Dos_kbc.press k ~hz:pc_hz ~now:!clock 0x1E61;
  check "no IRQ1 with bit 0 clear" (not (Dos_kbc.latch k ~hz:pc_hz ~now:!clock));
  check "but the byte is there" (Dos_kbc.status k land 1 = 1)

(* A program that talks to both with interrupts off and polls bit 0 of port
   0x64: AAh to the controller, then EDh and 07h to the keyboard. *)
let talker_off = 0x140

let talker =
  String.concat ""
    [ "\xfa";                     (* 0x100 cli *)
      "\xb0\xaa\xe6\x64";         (* 0x101 mov al,AAh; out 64h,al *)
      "\xe8\x1c\x00";             (* 0x105 call 0124h *)
      "\xa2\x40\x01";             (* 0x108 mov [0140h],al *)
      "\xb0\xed\xe6\x60";         (* 0x10b mov al,EDh; out 60h,al *)
      "\xe8\x12\x00";             (* 0x10f call 0124h *)
      "\xa2\x41\x01";             (* 0x112 mov [0141h],al *)
      "\xb0\x07\xe6\x60";         (* 0x115 mov al,07h; out 60h,al *)
      "\xe8\x08\x00";             (* 0x119 call 0124h *)
      "\xa2\x42\x01";             (* 0x11c mov [0142h],al *)
      "\xb8\x00\x4c\xcd\x21";     (* 0x11f mov ax,4C00h; int 21h *)
      "\xe4\x64";                 (* 0x124 in al,64h *)
      "\xa8\x01";                 (* 0x126 test al,1 *)
      "\x74\xfa";                 (* 0x128 jz 0124h *)
      "\xe4\x60";                 (* 0x12a in al,60h *)
      "\xc3";                     (* 0x12c ret *)
      String.make 19 '\000';      (* 0x12d *)
      "\x00\x00\x00" ]            (* 0x140 the three answers *)

let test_program_talks () =
  let m = machine talker in
  ignore (run_to m tap_steps (fun _ -> Dos_machine.exited m));
  check "the program got its answers" (Dos_machine.exited m);
  check_answers "55h FAh FAh" (List.init 3 (fun i -> code_byte m (talker_off + i))) [ 0x55; 0xFA; 0xFA ];
  check "the LEDs it set" (Dos_kbc.leds (Dos_ports.kbc m.Dos_state.ports) = 0x07)

(* A snapshot while both chips wait for a command's byte. *)
let test_snapshot_mid_command () =
  let m = machine spin in
  let k = Dos_ports.kbc m.Dos_state.ports in
  Dos_kbc.write_data k ~hz:pc_hz ~now:0 0xED;
  Dos_kbc.write_command k ~hz:pc_hz 0xD2;
  let resumed = restore (save m) in
  List.iter
    (fun c ->
      let k = Dos_ports.kbc c.Dos_state.ports in
      Dos_kbc.write_data k ~hz:pc_hz ~now:0 0x77;
      Dos_kbc.write_data k ~hz:pc_hz ~now:0 0x03)
    [ m; resumed ];
  check "the restored machine is the same" (save m = save resumed);
  let start = !clock in
  check "both took D2h's byte, then the LED byte"
    (List.for_all
       (fun c ->
         let k = Dos_ports.kbc c.Dos_state.ports in
         clock := start;
         Dos_kbc.leds k = 0x03 && answers k = [ 0x77; 0xFA ])
       [ m; resumed ])

let () =
  test_controller_commands ();
  test_keyboard_commands ();
  test_program_talks ();
  test_snapshot_mid_command ();
  test_hook_sees_make_then_break ();
  test_rollover ();
  test_upper_case_is_shifted ();
  test_modifiers_from_the_table ();
  test_keymap ();
  test_every_printable_character_has_its_key ();
  test_bios_ctrl_alt_state ();
  test_hook_chains_to_bios ();
  test_bios_shift_state ();
  test_polling_with_irq1_masked ();
  test_pic ();
  test_snapshot_mid_key ();
  test_a_held_key_stays_down ();
  test_a_held_key_repeats ();
  test_keys_change_while_one_is_down ();
  test_only_the_last_key_repeats ();
  test_held_keys_share_shift ();
  test_a_modifier_is_held_by_itself ();
  test_hold_after_a_tap ();
  test_bios_reads_a_held_key_again ();
  test_watches_keys ();
  test_snapshot_with_a_key_down ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_endline "dos keyboard: all passed"
