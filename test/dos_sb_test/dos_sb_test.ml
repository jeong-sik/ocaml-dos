(* The Sound Blaster 2.0 DSP on its own: ports, answers, timing, and
   blocks pulled through a DMA controller.

   Contract: a reset (1 then 0 on 226h) answers AAh 20µs later. Commands
   and their parameter bytes go to 22Ch; answers come from 22Ah in order.
   A block takes one byte from DMA channel 1 every 256 - TC µs, waits on a
   masked channel without bursting, and raises the IRQ when its last byte
   is taken. An IRQ not yet acknowledged through 22Eh swallows the next. *)

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

let check_int name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %X want %X\n%!" name got want
  end

let hz = Dos_ports.speed_hz Dos_ports.pc_speed
let us n = n * hz / 1_000_000

(* An SB 2.0 plays one DAC on both sides: its 8-bit value less 80h, and
   its next change. *)
let mono_at sb c =
  let l, r, next = Dos_sb.output_at sb c in
  check "an SB 2.0 plays the same on both sides" (l = r);
  check "an 8-bit sample plays at 256 times its step" (l land 0xFF = 0);
  (l asr 8, next)

type rig = { sb : Dos_sb.t; dma : Dos_dma.byte Dos_dma.t; mem : Bytes.t; mutable now : int }

let rig () =
  { sb = Dos_sb.create Dos_sb.Sb2; dma = Dos_dma.create (); mem = Bytes.make 0x100000 '\000'; now = 1_000 }

let reset_port = 0x226
let data_port = 0x22A
let write_port = 0x22C
let status_port = 0x22E

let inp r p =
  match Dos_sb.port_in r.sb p with
  | Some v -> v
  | None -> check (Printf.sprintf "port %X answers" p) false; -1

let out r p v =
  check (Printf.sprintf "port %X takes writes" p) (Dos_sb.port_out r.sb ~hz ~now:r.now p v)
let cmd r bytes = List.iter (out r write_port) bytes

(* Runs the DSP to cycle [at]; true when it raised the IRQ on the way. *)
let advance_to r at =
  r.now <- at;
  Dos_sb.advance r.sb ~hz ~now:at ~dma:r.dma ~mem:r.mem

let read_answers r =
  let rec go acc =
    if inp r status_port land 0x80 <> 0 then go (inp r data_port :: acc) else List.rev acc
  in
  go []

let check_answers name r want =
  let got = read_answers r in
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got [%s] want [%s]\n%!" name
      (String.concat " " (List.map (Printf.sprintf "%02X") got))
      (String.concat " " (List.map (Printf.sprintf "%02X") want))
  end

(* DMA channel 1 set up to read [n] bytes at 1000h:0000h. *)
let dma_out r p v = ignore (Dos_dma.port_out r.dma p v)

let setup_dma ?(mode = 0x49) r n =
  dma_out r 0x0C 0;
  dma_out r 0x0B mode;
  dma_out r 0x02 0x00;
  dma_out r 0x02 0x00;
  dma_out r 0x03 ((n - 1) land 0xFF);
  dma_out r 0x03 ((n - 1) lsr 8);
  dma_out r 0x83 0x01;
  dma_out r 0x0A 0x01

let dma_count r =
  dma_out r 0x0C 0;
  let lo = Option.get (Dos_dma.port_in r.dma 0x03) in
  let hi = Option.get (Dos_dma.port_in r.dma 0x03) in
  (hi lsl 8) lor lo

(* 40h D3h: 45µs a byte. *)
let tc = 0xD3
let byte_time = us (256 - tc)
let set_rate r = cmd r [ 0x40; tc ]

let play_once r n = cmd r [ 0x14; (n - 1) land 0xFF; (n - 1) lsr 8 ]

(* Advances one byte time at a time; the steps at which the IRQ rose. *)
let irq_steps r steps =
  List.filter_map
    (fun i -> if advance_to r (r.now + byte_time) then Some i else None)
    (List.init steps (fun i -> i + 1))

let test_power_on () =
  let r = rig () in
  check_int "read status at power-on" (inp r status_port) 0x2A;
  check_int "write status at power-on" (inp r write_port) 0x2A;
  check_int "read data repeats AAh" (inp r data_port) 0xAA;
  check_int "226h reads FFh" (inp r reset_port) 0xFF;
  check "224h is not the DSP's" (Dos_sb.port_in r.sb 0x224 = None);
  check "228h writes are not the DSP's" (not (Dos_sb.port_out r.sb ~hz ~now:0 0x228 0));
  check "nothing scheduled" (Dos_sb.due_at r.sb = max_int)

let test_reset () =
  let r = rig () in
  cmd r [ 0xE1 ];
  out r reset_port 1;
  check_int "busy while held" (inp r write_port) 0xFF;
  check_int "reset drops answers" (inp r status_port) 0x2A;
  out r reset_port 0;
  let ready = r.now + us 20 in
  check_int "AAh is due 20us after release" (Dos_sb.due_at r.sb) ready;
  ignore (advance_to r (ready - 1));
  check_int "not yet" (inp r status_port) 0x2A;
  check_int "still busy" (inp r write_port) 0xFF;
  ignore (advance_to r ready);
  check_int "ready for commands" (inp r write_port) 0x2A;
  check_answers "reset answers AAh" r [ 0xAA ];
  check_int "read data repeats the last" (inp r data_port) 0xAA;
  out r reset_port 0;
  check "0 without a held reset does nothing" (Dos_sb.due_at r.sb = max_int)

(* A reset stops the block and forgets the speaker. *)
let test_reset_stops () =
  let r = rig () in
  setup_dma r 4;
  set_rate r;
  cmd r [ 0xD1 ];
  play_once r 4;
  out r reset_port 1;
  out r reset_port 0;
  check_int "only the reset is due" (Dos_sb.due_at r.sb) (r.now + us 20);
  check "no block after a reset" (irq_steps r 6 = []);
  check_int "DMA untouched" (dma_count r) 3;
  ignore (read_answers r);
  cmd r [ 0xD8 ];
  check_answers "speaker off after a reset" r [ 0x00 ]

let test_answers () =
  let r = rig () in
  cmd r [ 0xE1 ];
  check_int "an answer waits: 22Eh AAh" (inp r status_port) 0xAA;
  check_answers "E1h: DSP 2.01" r [ 0x02; 0x01 ];
  cmd r [ 0xE0; 0x5A ];
  check_answers "E0h inverts" r [ 0xA5 ];
  cmd r [ 0xE4; 0x33; 0xE8 ];
  check_answers "E4h/E8h test register" r [ 0x33 ];
  cmd r [ 0xD8 ];
  check_answers "speaker off after power-on" r [ 0x00 ];
  cmd r [ 0xD1; 0xD8 ];
  check_answers "D1h speaker on" r [ 0xFF ];
  cmd r [ 0xD3; 0xD8 ];
  check_answers "D3h speaker off" r [ 0x00 ];
  cmd r [ 0xF8 ];
  check_answers "F8h" r [ 0x00 ];
  cmd r [ 0x20 ];
  check_answers "20h silent input" r [ 0x7F ];
  cmd r [ 0xE1; 0xE1 ];
  check_answers "E1h flushes what was unread" r [ 0x02; 0x01 ]

(* 20h answers without flushing, so every 20h that runs shows. *)
let test_parameters () =
  let r = rig () in
  cmd r [ 0x10; 0x20 ];
  check_answers "10h swallows one byte" r [];
  cmd r [ 0x20 ];
  check_answers "then commands parse again" r [ 0x7F ];
  cmd r [ 0x24; 0x20; 0x20; 0x20 ];
  check_answers "24h (DMA input, unmodelled) swallows two" r [ 0x7F ];
  cmd r [ 0x38; 0x20; 0x20 ];
  check_answers "38h (MIDI, unmodelled) swallows one" r [ 0x7F ];
  cmd r [ 0x30; 0x20 ];
  check_answers "30h takes none" r [ 0x7F ]

let test_trigger_irq () =
  let r = rig () in
  cmd r [ 0xF2 ];
  let due = r.now + us 10 in
  check_int "F2h fires 10us later" (Dos_sb.due_at r.sb) due;
  check "not before" (not (advance_to r (due - 1)));
  check "F2h raises the IRQ" (advance_to r due);
  check "once" (not (advance_to r (due + 1)));
  check "the line stays high" (Dos_sb.irq_line r.sb);
  cmd r [ 0xF2 ];
  check "an unacknowledged IRQ swallows the next" (not (advance_to r (r.now + us 10)));
  ignore (inp r status_port);
  check "22Eh drops the line" (not (Dos_sb.irq_line r.sb));
  cmd r [ 0xF2 ];
  check "22Eh acknowledges" (advance_to r (r.now + us 10));
  cmd r [ 0x1C ];
  check "1Ch drops the line" (not (Dos_sb.irq_line r.sb))

let test_single_block () =
  let r = rig () in
  setup_dma r 4;
  set_rate r;
  play_once r 4;
  check_int "first byte one byte time later" (Dos_sb.due_at r.sb) (r.now + byte_time);
  let fired = irq_steps r 3 in
  check "no IRQ inside the block" (fired = []);
  check_int "DMA moved three bytes" (dma_count r) 0;
  check "IRQ on the last byte" (irq_steps r 1 = [ 1 ]);
  check "block over" (Dos_sb.due_at r.sb = max_int);
  check_int "DMA reached TC" (Option.get (Dos_dma.port_in r.dma 0x08)) 0x02

let test_masked_waits () =
  let r = rig () in
  setup_dma r 4;
  dma_out r 0x0A 0x05;
  set_rate r;
  play_once r 4;
  check "masked: no IRQ" (irq_steps r 10 = []);
  check_int "masked: DMA untouched" (dma_count r) 3;
  dma_out r 0x0A 0x01;
  ignore (advance_to r (r.now + 1));
  check_int "unmasked: one byte, no burst" (dma_count r) 2

let test_auto_init () =
  let r = rig () in
  setup_dma ~mode:0x59 r 3;
  set_rate r;
  cmd r [ 0x48; 0x02; 0x00; 0x1C ];
  check "IRQ every three bytes" (irq_steps r 3 = [ 3 ]);
  cmd r [ 0x14; 0x00; 0x00 ];
  check "a new transfer drops the line" (not (Dos_sb.irq_line r.sb));
  cmd r [ 0xDA; 0x48; 0x02; 0x00; 0x1C ];
  ignore (inp r status_port);
  check "and again" (irq_steps r 3 = [ 3 ]);
  check "lost without 22Eh" (irq_steps r 3 = []);
  ignore (inp r status_port);
  cmd r [ 0xDA ];
  check "DAh lets the block finish" (irq_steps r 3 = [ 3 ]);
  check "then stops" (Dos_sb.due_at r.sb = max_int)

let test_auto_to_single () =
  let r = rig () in
  setup_dma ~mode:0x59 r 3;
  set_rate r;
  cmd r [ 0x48; 0x02; 0x00; 0x1C ];
  ignore (irq_steps r 1);
  play_once r 2;
  check "the auto block ends first" (irq_steps r 2 = [ 2 ]);
  ignore (inp r status_port);
  check "then the queued single block" (irq_steps r 2 = [ 2 ]);
  check "then nothing" (Dos_sb.due_at r.sb = max_int)

let test_pause () =
  let r = rig () in
  setup_dma r 4;
  set_rate r;
  play_once r 4;
  ignore (irq_steps r 1);
  cmd r [ 0xD0 ];
  check "D0h pauses" (Dos_sb.due_at r.sb = max_int);
  check_int "paused DMA stays" (dma_count r) 2;
  r.now <- r.now + (100 * byte_time);
  cmd r [ 0xD4 ];
  check "D4h continues" (irq_steps r 3 = [ 3 ])

let test_silence () =
  let r = rig () in
  set_rate r;
  cmd r [ 0x80; 0x09; 0x00 ];
  check_int "80h: IRQ after ten byte times" (Dos_sb.due_at r.sb) (r.now + (10 * byte_time));
  check "80h raises the IRQ" (advance_to r (Dos_sb.due_at r.sb))

let test_time_constant () =
  let r = rig () in
  setup_dma r 2;
  cmd r [ 0x40; 0x9C; 0x14; 0x01; 0x00 ];
  check_int "40h 9Ch: 100us a byte" (Dos_sb.due_at r.sb) (r.now + us 100)

let test_snapshot () =
  let r = rig () in
  setup_dma ~mode:0x59 r 3;
  set_rate r;
  cmd r [ 0x48; 0x02; 0x00; 0x1C ];
  ignore (irq_steps r 1);
  cmd r [ 0xE1; 0x14; 0x01 ];   (* an answer unread, a command half in *)
  let w = Dos_snap_codec.writer () in
  Dos_sb.write_state w r.sb;
  let copy = { r with sb = Dos_sb.create Dos_sb.Sb2 } in
  Dos_sb.read_state (Dos_snap_codec.reader (Dos_snap_codec.contents w)) copy.sb;
  check_int "restored due time" (Dos_sb.due_at copy.sb) (Dos_sb.due_at r.sb);
  out copy write_port 0x00;    (* the high byte: a two-byte block *)
  let w = Dos_snap_codec.writer () in
  Dos_sb.write_state w copy.sb;
  let again = { copy with sb = Dos_sb.create Dos_sb.Sb2 } in
  Dos_sb.read_state (Dos_snap_codec.reader (Dos_snap_codec.contents w)) again.sb;
  check "restored auto block ends" (irq_steps again 2 = [ 2 ]);
  ignore (inp again status_port);
  check "restored queued block" (irq_steps again 2 = [ 2 ]);
  check "restored: then nothing" (Dos_sb.due_at again.sb = max_int);
  check_answers "restored answers" again [ 0x02; 0x01 ]

(* ---------- In the machine ---------- *)

let ports m = m.Dos_state.ports

let test_machine_without_card () =
  let m = Dos_machine.create () in
  check "no card by default" (Dos_ports.sound_blaster (ports m) = None);
  check_int "no card: 22Eh floats" (Dos_ports.port_in (ports m) 0x22E) 0xFF;
  check_int "no card: 228h floats" (Dos_ports.port_in (ports m) 0x228) 0xFF

(* The ports pass the machine's own CPU rate to the DSP: after the reset bit
   drops, AAh is due 20us of that rate later, at 4.77 MHz and at 25 MHz alike. *)
let test_machine_rate () =
  List.iter
    (fun mhz ->
      match Dos_ports.speed_of_mhz mhz with
      | Error e -> failwith e
      | Ok speed ->
        let m = Dos_machine.create ~speed ~sound_blaster:Dos_sb.Sb2 () in
        let p = ports m in
        (match Dos_ports.sound_blaster p with
         | None -> check "card present" false
         | Some sb ->
           let t0 = 10_000 in
           Dos_ports.set_now p t0;
           Dos_ports.port_out p 0x226 1;
           Dos_ports.port_out p 0x226 0;
           check_int (Printf.sprintf "%.2f MHz: AAh due 20us later" mhz) (Dos_sb.due_at sb)
             (t0 + (20 * Dos_ports.cpu_hz p / 1_000_000))))
    [ 4.77; 25.0 ]

(* 228h/229h belong to the card: without it they float, with it a read of
   228h reaches the OPL2 status at 388h and a DSP read port answers. *)
let test_machine_card_ports () =
  let without = ports (Dos_machine.create ()) in
  let card = ports (Dos_machine.create ~sound_blaster:Dos_sb.Sb2 ()) in
  check_int "no card: 22Ah floats" (Dos_ports.port_in without 0x22A) 0xFF;
  check_int "card: 22Ah is the DSP's AAh" (Dos_ports.port_in card 0x22A) 0xAA;
  check_int "card: 228h is the OPL2 status" (Dos_ports.port_in card 0x228)
    (Dos_ports.port_in card 0x388)

(* The card's 228h/229h reach the OPL2 at 388h/389h: arm timer 1 through
   the card's ports, read it expire through 388h (dos_opl_test's sequence). *)
let test_machine_fm_alias () =
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb2 () in
  let p = ports m in
  let write reg dat = Dos_ports.port_out p 0x228 reg; Dos_ports.port_out p 0x229 dat in
  write 0x04 0x60;
  write 0x04 0x80;
  (* A stopped OPL2 reads 06h; detection code masks it with E0h. *)
  let quiet = Dos_ports.port_in p 0x228 in
  check_int "228h reads the quiet OPL2 (& E0h)" (quiet land 0xE0) 0x00;
  check_int "228h reads what 388h reads" quiet (Dos_ports.port_in p 0x388);
  write 0x02 0xFF;
  write 0x04 0x21;
  Dos_ports.set_now p 900_000;
  check_int "388h sees the timer armed through 229h" (Dos_ports.port_in p 0x388 land 0xE0) 0xC0

(* A guest that finds the card the way detection code does, then plays a
   block:
     hook INT 0Fh; unmask IRQ 7; 226h <- 1, 0; wait 22Eh bit 7; [result] <- 22Ah
     wait 22Ch bit 7 clear; F2h; sti; wait for [flag]; [result1] <- [flag]
     [flag] <- 0; DMA 1: 4 bytes at 1000:0000; 40h D3h; 14h 03h 00h
     wait for [flag]; [result2] <- [flag]; int 20h
   handler: in al,22Eh; inc cs:[flag]; EOI; iret *)
let guest_program =
  "\xB8\x0F\x25\xBA\x8C\x01\xCD\x21\xE4\x21\x24\x7F\xE6\x21\xBA\x26"
  ^ "\x02\xB0\x01\xEE\xFE\xC8\xEE\xB2\x2E\xEC\xA8\x80\x74\xFB\xB2\x2A"
  ^ "\xEC\xA2\x9F\x01\xB2\x2C\xEC\xA8\x80\x75\xFB\xB0\xF2\xEE\xFB\xB9"
  ^ "\xFF\xFF\x80\x3E\x9E\x01\x00\x75\x02\xE2\xF7\xA0\x9E\x01\xA2\xA0"
  ^ "\x01\xC6\x06\x9E\x01\x00\xB0\x05\xE6\x0A\xE6\x0C\xB0\x49\xE6\x0B"
  ^ "\xB0\x00\xE6\x02\xE6\x02\xB0\x03\xE6\x03\xB0\x00\xE6\x03\xB0\x01"
  ^ "\xE6\x83\xB0\x01\xE6\x0A\xBA\x2C\x02\xB0\x40\xEE\xB0\xD3\xEE\xB0"
  ^ "\x14\xEE\xB0\x03\xEE\x30\xC0\xEE\xB9\xFF\xFF\x80\x3E\x9E\x01\x00"
  ^ "\x75\x02\xE2\xF7\xA0\x9E\x01\xA2\xA1\x01\xCD\x20\x50\x52\xBA\x2E"
  ^ "\x02\xEC\x2E\xFE\x06\x9E\x01\xB0\x20\xE6\x20\x5A\x58\xCF\x00\x00"
  ^ "\x00\x00"

let flag = 0x19E
let result = 0x19F
let result_irq = 0x1A0
let result_block = 0x1A1

let test_machine_guest () =
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb2 () in
  Dos_machine.load_com m guest_program;
  let base = Cpu86.seg m.Dos_state.cpu 3 lsl 4 in
  Dos_machine.run m ~max_steps:200_000;
  let at off = Char.code (Bytes.get m.Dos_state.mem (base + off)) in
  check_int "guest read AAh after the reset" (at result) 0xAA;
  check_int "F2h reached the guest's IRQ 7 handler once" (at result_irq) 1;
  check_int "the block's end reached it once" (at result_block) 1;
  check_int "the handler acknowledged" (at flag) 1;
  match Dos_ports.sound_blaster (ports m) with
  | None -> check "card present" false
  | Some sb -> check "line low after 22Eh" (not (Dos_sb.irq_line sb))

(* F2h with interrupts off, acknowledged through 22Eh before any STI: the
   PIC request goes away with the line, so no stale IRQ 7 comes later. *)
let test_machine_withdrawn_request () =
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb2 () in
  let p = ports m in
  let pic = Dos_ports.pic p in
  Dos_ports.port_out p 0x22C 0xF2;
  let sb = Option.get (Dos_ports.sound_blaster p) in
  let due = Dos_sb.due_at sb in
  Cpu86.set_flags m.Dos_state.cpu (Cpu86.flags m.Dos_state.cpu land lnot Cpu86.f_interrupt);
  Dos_machine.load_com m "\xFA\xEB\xFE";   (* cli; jmp $ *)
  Dos_machine.run m ~max_steps:2_000;
  check "IRQ 7 asked" (Cpu86.cycles m.Dos_state.cpu >= due && Dos_pic.requested pic Dos_pic.Sound_blaster);
  ignore (Dos_ports.port_in p 0x22E);
  check "22Eh withdrew the request" (not (Dos_pic.requested pic Dos_pic.Sound_blaster))

(* A snapshot keeps the card and its DSP. *)
let test_machine_snapshot () =
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb2 () in
  Dos_ports.port_out (ports m) 0x22C 0xE1;
  match Dos_snapshot.save m with
  | Error e -> check ("save: " ^ Dos_snapshot.save_error_to_string e) false
  | Ok s ->
    (match Dos_snapshot.restore s with
     | Error e -> check ("restore: " ^ Dos_snapshot.error_to_string e) false
     | Ok r ->
       check "restored machine has the card" (Dos_ports.sound_blaster (ports r) <> None);
       check_int "restored answer" (Dos_ports.port_in (ports r) 0x22A) 0x02);
    match Dos_snapshot.save (Dos_machine.create ()) with
    | Error e -> check ("save: " ^ Dos_snapshot.save_error_to_string e) false
    | Ok s ->
      (match Dos_snapshot.restore s with
       | Error e -> check ("restore: " ^ Dos_snapshot.error_to_string e) false
       | Ok r -> check "restored machine without the card" (Dos_ports.sound_blaster (ports r) = None))

(* RFC 0008 stage 2c: the card is a model byte where format 45 had a
   bool. Two fresh machines, one with an SB 2.0, first differ at that
   byte: 0 and 1, the bool's bytes. Their payloads are the ones the core
   before the models wrote (59db1cda), so its saves read the same and a
   machine without a new device writes the same bytes. A byte naming no
   model is refused.

   The digests change when a fresh machine's state changes on purpose
   (its BIOS data, say); then record them again from the core before the
   change and say why in the commit. *)
module C = Dos_snap_codec

let snapshot_header_len = String.length "OCAML-DOS-SNAPSHOT\000" + 8 + 32 + 16

let save_exn m =
  match Dos_snapshot.save m with
  | Ok s -> s
  | Error e -> failwith (Dos_snapshot.save_error_to_string e)

(* [s] with payload byte [i] set to [v] and the checksum made again *)
let with_payload_byte s i v =
  let payload = Bytes.of_string (String.sub s snapshot_header_len (String.length s - snapshot_header_len)) in
  Bytes.set_uint8 payload i v;
  let payload = Bytes.to_string payload in
  String.sub s 0 (snapshot_header_len - 16) ^ Digest.string payload ^ payload

let card_less_payload = "1d287d341684b2f7dad4658eb14182a4"
let sb2_payload = "a13f99e2b06b8673bff79de2f18d3d3e"

let payload_digest s =
  Digest.to_hex (Digest.string (String.sub s snapshot_header_len (String.length s - snapshot_header_len)))

let test_model_byte () =
  let one f = let w = C.writer () in f w; C.contents w in
  let r = C.range 0 1 in
  check "u8 0 is the bool false byte" (one (fun w -> C.put_u8 w ~what:"x" r 0) = one (fun w -> C.put_bool w false));
  check "u8 1 is the bool true byte" (one (fun w -> C.put_u8 w ~what:"x" r 1) = one (fun w -> C.put_bool w true));
  let none = save_exn (Dos_machine.create ()) and sb2 = save_exn (Dos_machine.create ~sound_blaster:Dos_sb.Sb2 ()) in
  let rec first_diff i = if none.[i] <> sb2.[i] then i else first_diff (i + 1) in
  let at = first_diff snapshot_header_len in
  check_int "no card writes 0" (Char.code none.[at]) 0;
  check_int "an SB 2.0 writes 1" (Char.code sb2.[at]) 1;
  check "a card-less machine's payload as before the models" (payload_digest none = card_less_payload);
  check "an SB 2.0 machine's payload as before the models" (payload_digest sb2 = sb2_payload);
  List.iter
    (fun v ->
      match Dos_snapshot.restore (with_payload_byte sb2 (at - snapshot_header_len) v) with
      | Error (Dos_snapshot.Corrupt _) -> ()
      | Error e -> check (Printf.sprintf "model %d: %s" v (Dos_snapshot.error_to_string e)) false
      | Ok _ -> check (Printf.sprintf "model %d refused" v) false)
    (* 2 is the SB Pro 2 (dos_sbpro_test); none above it is a model *)
    [ 3; 0xFF ]

(* The root environment at 0x500 with the program-name tail: the strings,
   the empty one that ends them, the word 1 and the name. *)
let int20 = "\xCD\x20"
let tail = "\000\001\000C:\\GAME.COM\000"
let comspec = "COMSPEC=C:\\COMMAND.COM\000"

let test_blaster () =
  let env ?mpu401 ?sound_blaster want =
    let m = Dos_machine.create ?mpu401 ?sound_blaster () in
    Dos_machine.load_com ~name:"game.com" m int20;
    Bytes.sub_string m.Dos_state.mem 0x5000 (String.length want)
  in
  let want = comspec ^ tail in
  check "no card: COMSPEC alone" (env want = want);
  let want = comspec ^ "BLASTER=A220 I7 D1 T3\000" ^ tail in
  check "an SB 2.0 adds BLASTER" (env ~sound_blaster:Dos_sb.Sb2 want = want);
  let want = comspec ^ "BLASTER=A220 I7 D1 T3 P330\000" ^ tail in
  check "with an MPU-401 it names 330h" (env ~mpu401:true ~sound_blaster:Dos_sb.Sb2 want = want);
  let want = comspec ^ tail in
  check "an MPU-401 alone adds nothing" (env ~mpu401:true want = want)

(* IRQ 7 before the guest hooks it lands in the BIOS default handler,
   which sends the EOI (SeaBIOS handle_hwpic1). A handler hooked later
   still gets the next one:
     sti; F2h; spin; hook INT 0Fh; in al,22Eh; F2h; wait for [flag]; int 20h *)
let unhooked_then_hooked =
  "\xFB\xBA\x2C\x02\xB0\xF2\xEE\xB9\xC8\x00\xE2\xFE\xB8\x0F\x25\xBA\x2B\x01\xCD\x21"
  ^ "\xBA\x2E\x02\xEC\xB2\x2C\xB0\xF2\xEE\xB9\xFF\xFF\x80\x3E\x3D\x01\x00\x75\x02\xE2"
  ^ "\xF7\xCD\x20\x50\x52\xBA\x2E\x02\xEC\x2E\xFE\x06\x3D\x01\xB0\x20\xE6\x20\x5A\x58"
  ^ "\xCF\x00"

let unhooked_flag = 0x13D

(* OCW3 0Bh: the next read of 20h is the in-service register. *)
let in_service pic =
  Dos_pic.write_command pic Dos_pic.Master 0x0B;
  let isr = Dos_pic.read_command pic Dos_pic.Master in
  Dos_pic.write_command pic Dos_pic.Master 0x0A;
  isr

let test_machine_unhooked_irq () =
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb2 () in
  Dos_machine.load_com m unhooked_then_hooked;
  let base = Cpu86.seg m.Dos_state.cpu 3 lsl 4 in
  Dos_machine.run m ~max_steps:300_000;
  check_int "the hooked handler got the second IRQ 7"
    (Char.code (Bytes.get m.Dos_state.mem (base + unhooked_flag))) 1;
  check_int "nothing left in service" (in_service (Dos_ports.pic (ports m))) 0

(* The default handler alone: with IRQ 7 in service, a software INT 0Fh
   sends the EOI and changes nothing else -- AX, the BIOS tick, memory.
     cli; mov ax,1234h; int 0Fh; mov [0200h],ax; int 20h *)
let call_default = "\xFA\xB8\x34\x12\xCD\x0F\xA3\x00\x02\xCD\x20"

let test_default_handler () =
  let m = Dos_machine.create () in
  let pic = Dos_ports.pic (ports m) in
  let ivt v = Dos_state.rd16 m (v * 4) lor (Dos_state.rd16 m ((v * 4) + 2) lsl 16) in
  List.iter
    (fun v -> check_int (Printf.sprintf "IRQ vector %02Xh is the default handler" v) (ivt v) (ivt 0x0F))
    [ 0x0A; 0x0B; 0x0C; 0x0D; 0x0E ];
  check "software vectors keep the plain IRET" (ivt 0x0F <> ivt 0x70);
  Dos_pic.raise_irq pic Dos_pic.Sound_blaster;
  Dos_pic.acknowledge pic Dos_pic.Sound_blaster;
  let tick = Dos_state.rd16 m 0x46C in
  Dos_machine.load_com m call_default;
  let base = Cpu86.seg m.Dos_state.cpu 3 lsl 4 in
  Dos_machine.run m ~max_steps:1_000;
  check_int "the default handler sent the EOI" (in_service pic) 0;
  check_int "it kept AX" (Dos_state.rd16 m (base + 0x200)) 0x1234;
  check_int "it left the tick alone" (Dos_state.rd16 m 0x46C) tick

(* ADPCM: a byte holds 2 (4-bit), 3 (2.6-bit) or 4 (2-bit) samples, so it
   takes that many sample times. *)
let irq_steps_every r dt steps =
  List.filter_map
    (fun i -> if advance_to r (r.now + dt) then Some i else None)
    (List.init steps (fun i -> i + 1))

let test_adpcm_once () =
  List.iter
    (fun (code, per_byte, name) ->
      let r = rig () in
      setup_dma r 3;
      set_rate r;
      cmd r [ code; 0x02; 0x00 ];
      let dt = us ((256 - tc) * per_byte) in
      check_int (name ^ ": first byte") (Dos_sb.due_at r.sb) (r.now + dt);
      check (name ^ ": IRQ after three bytes") (irq_steps_every r dt 3 = [ 3 ]);
      check (name ^ ": then idle") (Dos_sb.due_at r.sb = max_int))
    [ (0x74, 2, "74h 4-bit"); (0x75, 2, "75h 4-bit ref"); (0x76, 3, "76h 2.6-bit");
      (0x77, 3, "77h 2.6-bit ref"); (0x16, 4, "16h 2-bit"); (0x17, 4, "17h 2-bit ref");
      (0x15, 1, "15h as 14h") ]

let test_adpcm_auto () =
  List.iter
    (fun (code, per_byte, name) ->
      let r = rig () in
      setup_dma ~mode:0x59 r 2;
      set_rate r;
      cmd r [ 0x48; 0x01; 0x00; code ];
      let dt = us ((256 - tc) * per_byte) in
      check (name ^ ": IRQ every two bytes") (irq_steps_every r dt 2 = [ 2 ]);
      ignore (inp r status_port);
      check (name ^ ": again") (irq_steps_every r dt 2 = [ 2 ]))
    [ (0x7D, 2, "7Dh"); (0x7F, 3, "7Fh"); (0x1F, 4, "1Fh") ]

let test_midi_uart () =
  List.iter
    (fun code ->
      let r = rig () in
      cmd r [ code; 0xE1; 0x14; 0x00; 0x00; 0x90 ];
      check_answers (Printf.sprintf "%02Xh: later bytes are MIDI, not commands" code) r [];
      check (Printf.sprintf "%02Xh: no DMA from MIDI bytes" code) (Dos_sb.due_at r.sb = max_int);
      out r reset_port 1;
      out r reset_port 0;
      ignore (advance_to r (r.now + us 20));
      ignore (read_answers r);
      cmd r [ 0xE1 ];
      check_answers (Printf.sprintf "%02Xh: a reset leaves UART mode" code) r [ 0x02; 0x01 ])
    [ 0x34; 0x35 ];
  let r = rig () in
  cmd r [ 0x36; 0xE1 ];
  check_answers "36h stays in command mode" r [ 0x02; 0x01 ]

let test_adpcm_snapshot () =
  let r = rig () in
  setup_dma r 4;
  set_rate r;
  cmd r [ 0x76; 0x03; 0x00 ];
  let dt = us ((256 - tc) * 3) in
  ignore (advance_to r (r.now + dt));
  cmd r [ 0x34 ];
  let w = Dos_snap_codec.writer () in
  Dos_sb.write_state w r.sb;
  let copy = { r with sb = Dos_sb.create Dos_sb.Sb2 } in
  Dos_sb.read_state (Dos_snap_codec.reader (Dos_snap_codec.contents w)) copy.sb;
  check "restored ADPCM block keeps its byte time" (irq_steps_every copy dt 3 = [ 3 ]);
  cmd copy [ 0xE1 ];
  check_answers "restored UART mode" copy []

(* The codes of the next [count] bytes of a block already playing. *)
let decoded_more r ~per_byte count =
  let dt = us ((256 - tc) * per_byte) in
  List.concat_map
    (fun _ ->
      let at = r.now + dt in
      ignore (advance_to r at);
      ignore (inp r status_port);
      List.init per_byte (fun k -> fst (mono_at r.sb (at + (k * dt / per_byte))) + 0x80))
    (List.init count Fun.id)

(* ADPCM decoding (RFC 0008). The expected values are worked by hand from
   the RFC's rule: a code of sign s and magnitude m in row r moves the
   sample by ((2m + 1) << r) >> 1, kept in 0..255; m = 0 moves the row
   down, the top magnitudes move it up. Each byte plays its codes one
   after another over its time; a reference byte plays as itself. *)
let data_at = 0x10000

(* Plays [bytes] with [code] and returns the DAC value (0..255) of every
   code in order, checking that code k of n starts k * dt / n cycles into
   its byte and holds until the next one. *)
let decoded ?(speaker = true) ?(auto = false) ?(r = rig ()) ~code ~per_byte bytes =
  let n = List.length bytes in
  List.iteri (fun i b -> Bytes.set_uint8 r.mem (data_at + i) b) bytes;
  if auto then setup_dma ~mode:0x59 r n else setup_dma r n;
  set_rate r;
  if speaker then cmd r [ 0xD1 ];
  if auto then cmd r [ 0x48; (n - 1) land 0xFF; (n - 1) lsr 8; code ]
  else cmd r [ code; (n - 1) land 0xFF; (n - 1) lsr 8 ];
  let dt = us ((256 - tc) * per_byte) in
  List.concat_map
    (fun _ ->
      let at = r.now + dt in
      ignore (advance_to r at);
      ignore (inp r status_port);
      let first, _ = mono_at r.sb at in
      (* a reference byte is one value; a code byte is [per_byte] *)
      let rec codes k acc =
        let c = at + (k * dt / per_byte) in
        let v, next = mono_at r.sb c in
        let more = k + 1 < per_byte && next <> max_int in
        if more then
          check_int (Printf.sprintf "%02Xh: code %d ends where code %d begins" code k (k + 1))
            next (at + ((k + 1) * dt / per_byte));
        if more then codes (k + 1) ((v + 0x80) :: acc) else List.rev ((v + 0x80) :: acc)
      in
      if per_byte = 1 then [ first + 0x80 ] else codes 0 [])
    bytes

let check_list name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got [%s] want [%s]\n%!" name
      (String.concat " " (List.map string_of_int got))
      (String.concat " " (List.map string_of_int want))
  end

let test_adpcm_decode () =
  (* 4-bit: 80h is the reference; 77h climbs two rows, 7Fh climbs and
     falls at the top row, 08h (two zero magnitudes) steps down twice,
     77h 77h reach 255 and stay there, 11h holds at 255, FFh falls. *)
  let r = rig () in
  check_list "75h: reference, then codes"
    (decoded ~r ~code:0x75 ~per_byte:2 [ 0x80; 0x77; 0x7F; 0x08; 0x77; 0x77; 0x11; 0xFF ])
    [ 128; 135; 150; 180; 120; 124; 122; 137; 167; 227; 255; 255; 255; 195; 135 ];
  (* 74h has no reference: it goes on from 135 in row 3 *)
  check_list "74h: goes on from the last block"
    (decoded ~r ~code:0x74 ~per_byte:2 [ 0x00 ]) [ 139; 141 ];
  (* a reference puts the row back at 0: 70h then moves by 7 and 1, not
     by the 60 and 4 of row 3 *)
  check_list "75h: the reference resets the row"
    (decoded ~r ~code:0x75 ~per_byte:2 [ 0x80; 0x70 ]) [ 128; 135; 136 ];
  (* below 0 the sample stays at 0 *)
  check_list "75h: kept at 0"
    (decoded ~r ~code:0x75 ~per_byte:2 [ 0x05; 0xFF ]) [ 5; 0; 0 ];
  (* a reset puts the decoder back at 80h in row 0 *)
  out r reset_port 1;
  out r reset_port 0;
  ignore (advance_to r (r.now + us 20));
  ignore (read_answers r);
  check_list "74h after a reset: from 80h, row 0"
    (decoded ~r ~code:0x74 ~per_byte:2 [ 0x70 ]) [ 135; 136 ];
  check_list "74h at power-on: from 80h, row 0"
    (decoded ~code:0x74 ~per_byte:2 [ 0x70 ]) [ 135; 136 ];
  (* 2.6-bit: the third code of a byte is bits 1-0 as sign and high
     magnitude bit, the low bit 0 (01b plays as 010b, +10 in row 2); 6Ch
     climbs to the fifth row, where magnitude 0 moves by 8 *)
  check_list "77h: three codes a byte"
    (decoded ~code:0x77 ~per_byte:3 [ 0x40; 0x6D; 0xF3; 0x6C ])
    [ 64; 67; 74; 84; 70; 66; 56; 70; 98; 106 ];
  (* 2-bit: six rows, the last moving by 16 and 48 *)
  check_list "17h: four codes a byte"
    (decoded ~code:0x17 ~per_byte:4 [ 0xF0; 0x55; 0x55; 0xE3 ])
    [ 240; 241; 244; 250; 255; 255; 255; 255; 255; 207; 191; 199; 187 ];
  (* the speaker off: silence that holds (one 0 a byte, 80h here), and
     the decoder still runs *)
  let r = rig () in
  check_list "75h, speaker off: silent"
    (decoded ~speaker:false ~r ~code:0x75 ~per_byte:2 [ 0x80; 0x77 ]) [ 128; 128 ];
  cmd r [ 0xD1 ];
  check_list "the decoder ran while the speaker was off"
    (decoded ~r ~code:0x74 ~per_byte:2 [ 0x77 ]) [ 180; 240 ]

(* A reset in the middle of a byte holds the DAC: the codes still to
   come in that byte do not play after the speaker is back on. *)
let test_adpcm_reset_holds () =
  let r = rig () in
  check_list "17h: two bytes"
    (decoded ~r ~code:0x17 ~per_byte:4 [ 0xF0; 0x55 ]) [ 240; 241; 244; 250; 255 ];
  let dt = us ((256 - tc) * 4) in
  r.now <- r.now + (dt / 4) + 1;
  out r reset_port 1;
  out r reset_port 0;
  ignore (advance_to r (r.now + us 20));
  ignore (read_answers r);
  cmd r [ 0xD1 ];
  check_int "the DAC holds the code playing at the reset"
    (fst (mono_at r.sb (r.now + dt)) + 0x80) 244

(* 7Dh: only the first block starts with a reference; the auto-init
   blocks after it take their first byte as codes. *)
let test_adpcm_auto_reference () =
  let r = rig () in
  let got = decoded ~auto:true ~r ~code:0x7D ~per_byte:2 [ 0x80; 0x77 ] in
  check_list "7Dh: the first block's reference" got [ 128; 135; 150 ];
  let again = decoded_more r ~per_byte:2 2 in
  check_list "7Dh: the next block's first byte is codes" again [ 148; 149; 156; 171 ]

let test_adpcm_pause_and_queue () =
  let r = rig () in
  setup_dma r 4;
  set_rate r;
  cmd r [ 0x74; 0x03; 0x00; 0xD0; 0xD4 ];
  check_int "D4h resumes at the ADPCM byte time" (Dos_sb.due_at r.sb) (r.now + us ((256 - tc) * 2));
  let r = rig () in
  setup_dma ~mode:0x59 r 2;
  set_rate r;
  cmd r [ 0x48; 0x01; 0x00; 0x1C; 0x16; 0x01; 0x00 ];
  check "the PCM auto block ends first" (irq_steps r 2 = [ 2 ]);
  ignore (inp r status_port);
  check_int "the queued 2-bit block takes four sample times a byte"
    (Dos_sb.due_at r.sb - r.now) (us ((256 - tc) * 4))

let () =
  test_power_on ();
  test_reset ();
  test_reset_stops ();
  test_answers ();
  test_parameters ();
  test_trigger_irq ();
  test_single_block ();
  test_masked_waits ();
  test_auto_init ();
  test_auto_to_single ();
  test_pause ();
  test_silence ();
  test_time_constant ();
  test_snapshot ();
  test_adpcm_once ();
  test_adpcm_auto ();
  test_midi_uart ();
  test_adpcm_snapshot ();
  test_adpcm_pause_and_queue ();
  test_adpcm_decode ();
  test_adpcm_auto_reference ();
  test_adpcm_reset_holds ();
  test_machine_without_card ();
  test_machine_rate ();
  test_machine_card_ports ();
  test_machine_fm_alias ();
  test_machine_guest ();
  test_machine_withdrawn_request ();
  test_machine_snapshot ();
  test_model_byte ();
  test_blaster ();
  test_machine_unhooked_irq ();
  test_default_handler ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_string "dos sound blaster: all passed\n"
