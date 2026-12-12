(* RFC 0008 stage 3b1: the Sound Blaster 16's DSP. It answers 4.05 and
   Creative's copyright line; 41h and 42h set a rate in Hz; Bxh and Cxh
   play signed or unsigned, mono or stereo blocks, the 16-bit ones through
   DMA 5 of the card's own second controller, ending with the 16-bit IRQ
   that 22Fh acknowledges; D5h, D6h and D9h act on 16-bit transfers only;
   its stereo starts left; D1h and D3h only set a flag; its mixer answers
   0Eh and 80h-82h; and its snapshot record carries all of it. Stage 3b2:
   the CT1745's volumes scale the DACs and the FM chip from the write on
   (the chip on its own: test/dos_sb_mixer_test). *)

module C = Dos_snap_codec

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

let check_int name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %d (%Xh) want %d (%Xh)\n%!" name got got want want
  end

let hz = Dos_ports.speed_hz Dos_ports.pc_speed
let us n = n * hz / 1_000_000

(* ---------- the DSP on its own ---------- *)

type rig = {
  sb : Dos_sb.t;
  dma : Dos_dma.byte Dos_dma.t;
  dma16 : Dos_dma.word Dos_dma.t;
  mem : Bytes.t;
  mutable now : int;
}

let of_card sb ~mem ~now =
  match Dos_sb.dma16 sb with
  | Some dma16 -> { sb; dma = Dos_dma.create (); dma16; mem; now }
  | None -> failwith "an SB16 carries the second DMA controller"

let rig () = of_card (Dos_sb.create Dos_sb.Sb16) ~mem:(Bytes.make 0x100000 '\000') ~now:1_000

let reset_port = 0x226
let data_port = 0x22A
let write_port = 0x22C
let status_port = 0x22E
let ack16_port = 0x22F
let mixer_index = 0x224
let mixer_data = 0x225

let inp r p =
  match Dos_sb.port_in r.sb p with
  | Some v -> v
  | None -> check (Printf.sprintf "port %X answers" p) false; -1

let out r p v =
  check (Printf.sprintf "port %X takes writes" p) (Dos_sb.port_out r.sb ~hz ~now:r.now p v)

let cmd r bytes = List.iter (out r write_port) bytes

let advance_to r at =
  r.now <- at;
  Dos_sb.advance r.sb ~hz ~now:at ~dma:r.dma ~mem:r.mem

let read_answers r =
  let rec go acc =
    if inp r status_port land 0x80 <> 0 then go (inp r data_port :: acc) else List.rev acc
  in
  go []

let dsp_reset r =
  out r reset_port 1;
  out r reset_port 0;
  ignore (advance_to r (r.now + us 20));
  ignore (read_answers r)

let mixer_out r i v = out r mixer_index i; out r mixer_data v
let mixer_in r i = out r mixer_index i; inp r mixer_data

(* Mixer 82h: bit 0 the 8-bit IRQ, bit 1 the 16-bit one, bit 5 an SB16. *)
let irq_status = 0x82
let none_pending = 0x20
let pending8 = 0x21
let pending16 = 0x22

(* ---------- DMA ---------- *)

let bytes_at = 0x10000
let words_at = 0x20000

(* Single-cycle, memory to device, channel 1 of its controller; and the
   same with auto-init. *)
let read_once = 0x49
let read_auto = 0x59

(* DMA 1 reading [n] bytes at [bytes_at]. *)
let setup8 ?(mode = read_once) r n =
  let o p v = ignore (Dos_dma.port_out r.dma p v) in
  o 0x0C 0; o 0x0B mode; o 0x02 0x00; o 0x02 0x00;
  o 0x03 ((n - 1) land 0xFF); o 0x03 ((n - 1) lsr 8);
  o 0x83 (bytes_at lsr 16); o 0x0A 0x01

(* DMA 5 reading [n] words at [words_at]: address C4h, count C6h, single
   mask D4h, mode D6h, flip-flop D8h, page 8Bh. *)
let dma5_address = 0xC4
let dma5_count = 0xC6
let dma2_mask = 0xD4
let dma2_mode = 0xD6
let dma2_flip_flop = 0xD8
let dma5_page = 0x8B

let setup16 ?(mode = read_once) r n =
  let o p v = ignore (Dos_dma.port_out r.dma16 p v) in
  o dma2_flip_flop 0; o dma2_mode mode; o dma5_address 0x00; o dma5_address 0x00;
  o dma5_count ((n - 1) land 0xFF); o dma5_count ((n - 1) lsr 8);
  o dma5_page (words_at lsr 16); o dma2_mask 0x01

let load8 r l = List.iteri (fun i b -> Bytes.set_uint8 r.mem (bytes_at + i) b) l
let load16 r l = List.iteri (fun i w -> Bytes.set_uint16_le r.mem (words_at + (2 * i)) w) l

(* What the DACs put out for each kind of unit. *)
let s16 w = if w >= 0x8000 then w - 0x10000 else w
let u16 w = w - 0x8000
let s8 b = (if b >= 0x80 then b - 0x100 else b) * 256
let u8 b = (b - 0x80) * 256

let levels r =
  let l, rr, _ = Dos_sb.output_at r.sb r.now in
  (l, rr)

let show l = String.concat " " (List.map (fun (a, b) -> Printf.sprintf "%d/%d" a b) l)

(* ---------- commands ---------- *)

let rate = 8000
let period = hz / rate
let signed = 0x10
let stereo = 0x20

(* 41h with [rate], then [code] with its mode and the length of [n]
   units. *)
let start r code mode n =
  cmd r [ 0x41; rate lsr 8; rate land 0xFF; code; mode; (n - 1) land 0xFF; (n - 1) lsr 8 ]

(* The DACs at each unit's own time, [unit] cycles apart from the
   command's cycle; the IRQ comes with the last. *)
let units ?(unit = period) r name n =
  let t0 = r.now in
  List.init n (fun i ->
      let irq = advance_to r (t0 + ((i + 1) * unit)) in
      check (Printf.sprintf "%s: the IRQ with unit %d of %d" name (i + 1) n) (irq = (i = n - 1));
      levels r)

let test_version () =
  let r = rig () in
  check "the model it was made as" (Dos_sb.model r.sb = Dos_sb.Sb16);
  cmd r [ 0xE1 ];
  check "E1h: DSP 4.05" (read_answers r = [ 0x04; 0x05 ]);
  cmd r [ 0xE3 ];
  let line = "COPYRIGHT (C) CREATIVE TECHNOLOGY LTD, 1992." in
  let want = List.init (String.length line) (fun i -> Char.code line.[i]) @ [ 0 ] in
  check "E3h: the copyright line and its NUL" (read_answers r = want);
  (* the speaker flag is off at power-on: a D1h an ASP command swallows
     leaves it off *)
  cmd r [ 0x04; 0xD1; 0xD8 ];
  check "04h swallows its byte" (read_answers r = [ 0x00 ]);
  cmd r [ 0x0E; 0xD1; 0xD1; 0xD8 ];
  check "0Eh swallows two" (read_answers r = [ 0x00 ]);
  check "an SB Pro 2 has no second controller" (Dos_sb.dma16 (Dos_sb.create Dos_sb.Sb_pro2) = None);
  check "BLASTER" (Dos_sb.blaster Dos_sb.Sb16 = "A220 I7 D1 H5 T6")

let test_16bit () =
  let r = rig () in
  let words = [ 0x7FFF; 0x8000; 0x1234; 0xFFFF ] in
  load16 r words;
  setup16 r 4;
  let t0 = r.now in
  start r 0xB0 signed 4;
  check "nothing before the first unit's time" (not (advance_to r (t0 + period - 1)));
  check "and nothing played" (levels r = (0, 0));
  r.now <- t0;
  let got = units r "B0h signed" 4 in
  let want = List.map (fun w -> (s16 w, s16 w)) words in
  check (Printf.sprintf "signed 16-bit on both, speaker off: %s" (show got)) (got = want);
  check_int "the 16-bit IRQ" (mixer_in r irq_status) pending16;
  check "on the line" (Dos_sb.irq_line r.sb);
  ignore (inp r status_port);
  check "22Eh leaves it" (Dos_sb.irq_line r.sb);
  check_int "22Fh reads FFh" (inp r ack16_port) 0xFF;
  check "and takes it" (not (Dos_sb.irq_line r.sb));
  check_int "82h after" (mixer_in r irq_status) none_pending;
  load16 r [ 0x0000; 0xFFFF ];
  setup16 r 2;
  start r 0xB0 0x00 2;
  let got = units r "B0h unsigned" 2 in
  check (Printf.sprintf "unsigned 16-bit: %s" (show got)) (got = [ (u16 0, u16 0); (u16 0xFFFF, u16 0xFFFF) ]);
  ignore (inp r ack16_port);
  (* the channel masked: the block waits *)
  setup16 r 1;
  ignore (Dos_dma.port_out r.dma16 dma2_mask 0x05);
  let t0 = r.now in
  start r 0xB0 signed 1;
  check "a masked DMA 5 holds the block" (not (advance_to r (t0 + (4 * period))));
  ignore (Dos_dma.port_out r.dma16 dma2_mask 0x01);
  check "and it plays once unmasked" (advance_to r (r.now + 1))

let test_8bit () =
  let r = rig () in
  let bytes = [ 0x7F; 0x80; 0x01 ] in
  load8 r bytes;
  setup8 r 3;
  load16 r [ 0x5555; 0x5555; 0x5555 ];
  setup16 r 3;
  start r 0xC0 signed 3;
  let got = units r "C0h signed" 3 in
  check (Printf.sprintf "signed bytes from DMA 1: %s" (show got)) (got = List.map (fun b -> (s8 b, s8 b)) bytes);
  check_int "the 8-bit IRQ" (mixer_in r irq_status) pending8;
  ignore (inp r ack16_port);
  check "22Fh leaves it" (Dos_sb.irq_line r.sb);
  ignore (inp r status_port);
  check "22Eh takes it" (not (Dos_sb.irq_line r.sb));
  load8 r [ 0xC0 ];
  setup8 r 1;
  start r 0xC0 0x00 1;
  check "C0h unsigned" (units r "C0h unsigned" 1 = [ (u8 0xC0, u8 0xC0) ]);
  ignore (inp r status_port);
  (* 42h sets the rate as 41h does, here faster than 41h's: the first
     byte plays a 42h period in; 40h goes back to the time constant *)
  let input_rate = 20000 in
  load8 r [ 0x90; 0xA0 ];
  setup8 r 2;
  cmd r [ 0x42; input_rate lsr 8; input_rate land 0xFF; 0xC0; 0x00; 0x01; 0x00 ];
  check "42h: its own rate"
    (units ~unit:(hz / input_rate) r "42h" 2 = [ (u8 0x90, u8 0x90); (u8 0xA0, u8 0xA0) ]);
  ignore (inp r status_port);
  let tc = 0xD3 in
  load8 r [ 0xB0 ];
  setup8 r 1;
  cmd r [ 0x41; rate lsr 8; rate land 0xFF; 0x40; tc; 0xC0; 0x00; 0x00; 0x00 ];
  check "40h after 41h: 256 - TC us"
    (units ~unit:(us (256 - tc)) r "40h" 1 = [ (u8 0xB0, u8 0xB0) ])

let test_stereo () =
  let r = rig () in
  let words = [ 0x1000; 0x2000; 0x3000; 0x4000 ] in
  load16 r words;
  setup16 r 4;
  start r 0xB0 (signed lor stereo) 4;
  let got = units ~unit:(period / 2) r "B0h stereo" 4 in
  check
    (Printf.sprintf "left first, two units a period: %s" (show got))
    (got = [ (0x1000, 0); (0x1000, 0x2000); (0x3000, 0x2000); (0x3000, 0x4000) ]);
  ignore (inp r ack16_port);
  (* a mono block with the mixer's switch on plays both *)
  mixer_out r 0x0E 0x02;
  load8 r [ 0xC0 ];
  setup8 r 1;
  start r 0xC0 0x00 1;
  check "Cxh mono ignores the switch" (units r "C0h mono" 1 = [ (u8 0xC0, u8 0xC0) ]);
  ignore (inp r status_port);
  (* the old commands follow the switch, left first, one unit a TC *)
  let tc = 0xD3 in
  load8 r [ 0xA0; 0xB0; 0xC0 ];
  setup8 r 3;
  cmd r [ 0x40; tc; 0x14; 0x02; 0x00 ];
  let got = units ~unit:(us (256 - tc)) r "14h stereo" 3 in
  check
    (Printf.sprintf "14h with the switch: left, right, left: %s" (show got))
    (got = [ (u8 0xA0, u8 0xC0); (u8 0xA0, u8 0xB0); (u8 0xC0, u8 0xB0) ]);
  ignore (inp r status_port)

let test_first_unit () =
  let r = rig () in
  dsp_reset r;
  load16 r [ 0x1111 ];
  setup16 r 1;
  start r 0xB0 (signed lor stereo) 1;
  check "a lone stereo unit after a reset does not play"
    (units ~unit:(period / 2) r "lone" 1 = [ (0, 0) ]);
  ignore (inp r ack16_port);
  load16 r [ 0x2222; 0x3333 ];
  setup16 r 2;
  start r 0xB0 (signed lor stereo) 2;
  check "and moves no side" (units ~unit:(period / 2) r "pair" 2 = [ (0x2222, 0); (0x2222, 0x3333) ])

let test_auto () =
  let r = rig () in
  load16 r [ 1; 2; 3; 4 ];
  setup16 ~mode:read_auto r 4;
  let t0 = r.now in
  start r 0xB6 signed 2;
  let at n = t0 + (n * period) in
  let ack () = ignore (inp r ack16_port) in
  check "B6h: the first block of two" (advance_to r (at 2));
  ack ();
  cmd r [ 0xD0 ];
  check "D0h leaves a 16-bit transfer" (advance_to r (at 4));
  check "unit 4" (levels r = (4, 4));
  ack ();
  cmd r [ 0xD5; 0xD4 ];
  check "D5h pauses it, D4h does not go on" (not (advance_to r (at 8)));
  check "unit 4 holds" (levels r = (4, 4));
  cmd r [ 0xD6 ];
  check "D6h goes on, the channel wrapped" (not (advance_to r (at 9)) && levels r = (1, 1));
  cmd r [ 0xDA ];
  check "DAh leaves the 16-bit run" (advance_to r (at 10));
  ack ();
  cmd r [ 0xD9 ];
  check "D9h: this block is the last" (advance_to r (at 12));
  ack ();
  check "then it stops" (not (advance_to r (at 20)) && Dos_sb.due_at r.sb = max_int);
  check "on its last unit" (levels r = (4, 4))

let test_irqs () =
  let r = rig () in
  cmd r [ 0xF2 ];
  check "F2h: the 8-bit IRQ" (advance_to r (r.now + us 10));
  cmd r [ 0xF3 ];
  check "F3h: the 16-bit one at once" (advance_to r r.now);
  check_int "both pending" (mixer_in r irq_status) 0x23;
  cmd r [ 0xF2 ];
  check "an 8-bit raise while one is pending is lost" (not (advance_to r (r.now + us 10)));
  ignore (inp r status_port);
  check "the line stays up for the 16-bit one" (Dos_sb.irq_line r.sb);
  ignore (inp r ack16_port);
  check "and falls" (not (Dos_sb.irq_line r.sb));
  cmd r [ 0xF3 ];
  ignore (advance_to r r.now);
  load16 r [ 0 ];
  setup16 r 1;
  start r 0xB0 signed 1;
  check "a new transfer drops it" (not (Dos_sb.irq_line r.sb))

let test_speaker () =
  let r = rig () in
  cmd r [ 0xD3; 0x10; 0xC0 ];
  check "speaker off: 10h still sounds" (levels r = (u8 0xC0, u8 0xC0));
  cmd r [ 0xD8 ];
  check "D8h: off" (read_answers r = [ 0x00 ]);
  cmd r [ 0xD1; 0xD8 ];
  check "D8h: on" (read_answers r = [ 0xFF ])

let test_mixer () =
  let r = rig () in
  out r mixer_index 0x81;
  check_int "224h reads the index" (inp r mixer_index) 0x81;
  List.iter
    (fun (i, v) ->
      check_int (Printf.sprintf "%02Xh" i) (mixer_in r i) v;
      mixer_out r i 0xFF;
      check_int (Printf.sprintf "%02Xh after a write" i) (mixer_in r i) v)
    [ (0x80, 0x04); (0x81, 0x22); (irq_status, none_pending); (0x0C, 0x0A); (0x48, 0x0A) ];
  check_int "0Eh at power-on" (mixer_in r 0x0E) 0x11;
  mixer_out r 0x0E 0xFF;
  check_int "0Eh keeps the stereo switch" (mixer_in r 0x0E) 0x13;
  mixer_out r 0x00 0x00;
  check_int "00h turns it off" (mixer_in r 0x0E) 0x11;
  check_int "00h reads 00h" (mixer_in r 0x00) 0x00

(* ---------- the SB16's record ---------- *)

(* A copy of the rig through the snapshot records of the DSP (with its
   second controller) and the first controller. *)
let clone r =
  let w = C.writer () in
  Dos_sb.write_state w r.sb;
  Dos_dma.write_state w r.dma;
  let c = of_card (Dos_sb.create Dos_sb.Sb16) ~mem:(Bytes.copy r.mem) ~now:r.now in
  let rd = C.reader (C.contents w) in
  Dos_sb.read_state rd c.sb;
  Dos_dma.read_state rd c.dma;
  C.end_of_input rd;
  c

let bytes_of r =
  let w = C.writer () in
  Dos_sb.write_state w r.sb;
  C.contents w

(* [r] and each copy stepped to the same cycles: the IRQs, the mixer's
   82h, and the DACs from the [settled]th cycle on. A copy's DACs start at
   rest (they are sound, not machine state), so after a stereo unit only
   the side it played agrees until the other side's unit. *)
let agree ?(settled = 0) name r copies cycles =
  List.iteri
    (fun i at ->
      let irq = advance_to r at in
      List.iteri
        (fun j c ->
          let s = Printf.sprintf "%s, copy %d, cycle %d" name j at in
          check (s ^ ": IRQ") (advance_to c at = irq);
          if i >= settled then check (s ^ ": DACs") (levels c = levels r);
          check (s ^ ": 82h") (mixer_in c irq_status = mixer_in r irq_status))
        copies)
    cycles

let cmd_all rigs bytes = List.iter (fun c -> cmd c bytes) rigs

(* A stereo auto-init run of signed words through DMA 5, at 41h's rate:
   copies made after every byte of 41h and B6h, in a block, with an F3h
   raise still to come, with that IRQ pending, and while paused go on as
   the rig does. *)
let test_record () =
  let r = rig () in
  mixer_out r 0x0E 0x02;
  mixer_out r 0x32 0x48;
  out r mixer_index 0x81;
  load16 r [ 0x0100; 0x0200; 0x0300; 0x0400; 0x0500; 0x0600 ];
  setup16 ~mode:read_auto r 6;
  (* each byte goes to the rig and every copy made before it; a copy is
     made after it *)
  let copies = ref [] in
  List.iter
    (fun b ->
      cmd_all (r :: !copies) [ b ];
      let c = clone r in
      check (Printf.sprintf "the same bytes after %02Xh" b) (bytes_of c = bytes_of r);
      copies := !copies @ [ c ])
    [ 0x41; rate lsr 8; rate land 0xFF; 0xB6; signed lor stereo; 0x03 ];
  cmd_all (r :: !copies) [ 0x00 ];
  let first = List.hd !copies in
  check_int "the mixer index" (inp first mixer_index) 0x81;
  check_int "the stereo switch" (mixer_in first 0x0E) 0x13;
  check_int "a volume" (mixer_in first 0x32) 0x48;
  let t0 = r.now in
  let at n = t0 + (n * (period / 2)) in
  agree "the start" r !copies [ at 1 ];
  let in_block = clone r in
  let copies = !copies @ [ in_block ] in
  cmd_all (r :: copies) [ 0xF3 ];
  let raised = clone r in
  let copies = copies @ [ raised ] in
  agree ~settled:1 "F3h" r copies [ at 2 ];
  let pending = clone r in
  let copies = copies @ [ pending ] in
  agree ~settled:1 "a stereo auto-init run" r copies (List.init 12 (fun i -> at (i + 3)));
  List.iter (fun c -> ignore (inp c ack16_port)) (r :: copies);
  cmd r [ 0xD5 ];
  let paused = clone r in
  cmd_all [ r; paused ] [ 0xD6 ];
  agree ~settled:1 "paused" r [ paused ] (List.init 4 (fun i -> at (i + 16)))

(* ---------- the machine ---------- *)

let ports m = m.Dos_state.ports

let save_exn m =
  match Dos_snapshot.save m with
  | Ok s -> s
  | Error e -> failwith (Dos_snapshot.save_error_to_string e)

let snapshot_header_len = String.length "OCAML-DOS-SNAPSHOT\000" + 8 + 32 + 16

let test_machine_ports () =
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb16 () in
  let p = ports m in
  check "an SB16 brings an OPL3" (Dos_opl.chip (Dos_ports.opl p) = Dos_opl.Opl3);
  Dos_ports.port_out p dma2_flip_flop 0;
  Dos_ports.port_out p dma5_address 0x34;
  Dos_ports.port_out p dma5_address 0x12;
  Dos_ports.port_out p dma5_page 0x0A;
  Dos_ports.port_out p dma2_flip_flop 0;
  check_int "C4h: DMA 5's address" (Dos_ports.port_in p dma5_address) 0x34;
  check_int "its high byte" (Dos_ports.port_in p dma5_address) 0x12;
  check_int "8Bh: its page" (Dos_ports.port_in p dma5_page) 0x0A;
  check_int "an odd port is not the controller's" (Dos_ports.port_in p 0xC5) 0xFF;
  let pro = ports (Dos_machine.create ~sound_blaster:Dos_sb.Sb_pro2 ()) in
  Dos_ports.port_out pro dma5_page 0x0A;
  check_int "an SB Pro 2 machine: no 8Bh" (Dos_ports.port_in pro dma5_page) 0xFF;
  check_int "and no C4h" (Dos_ports.port_in pro dma5_address) 0xFF;
  let s = save_exn m in
  let none = save_exn (Dos_machine.create ()) in
  let rec first_diff i = if none.[i] <> s.[i] then i else first_diff (i + 1) in
  check_int "an SB16 writes model 3" (Char.code s.[first_diff snapshot_header_len]) 3;
  match Dos_snapshot.restore s with
  | Error e -> check ("restore: " ^ Dos_snapshot.error_to_string e) false
  | Ok r ->
    let q = ports r in
    check "restored model" (Option.map Dos_sb.model (Dos_ports.sound_blaster q) = Some Dos_sb.Sb16);
    check "restored OPL3" (Dos_opl.chip (Dos_ports.opl q) = Dos_opl.Opl3);
    check_int "restored page" (Dos_ports.port_in q dma5_page) 0x0A;
    check "saved again, the same bytes" (save_exn r = s)

let test_blaster_env () =
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb16 () in
  Dos_machine.load_com ~name:"game.com" m "\xCD\x20";
  let want = "COMSPEC=C:\\COMMAND.COM\000BLASTER=A220 I7 D1 H5 T6\000\000\001\000C:\\GAME.COM\000" in
  check "an SB16 sets H5 T6" (Bytes.sub_string m.Dos_state.mem 0x5000 (String.length want) = want)

(* ---------- sound through the machine ---------- *)

let w16 n = Printf.sprintf "%c%c" (Char.chr (n land 0xff)) (Char.chr ((n lsr 8) land 0xff))
let byte n = String.make 1 (Char.chr n)

let host_rate = Dos_audio.opl2_rate
let budget = 2_000_000
let psp = 0x10000

let out_al port v = "\xb0" ^ byte v ^ "\xe6" ^ byte port        (* mov al,v; out port,al *)
let dsp v = "\xb0" ^ byte v ^ "\xee"                              (* mov al,v; out dx,al *)
let to_dsp = "\xba" ^ w16 0x22C                                    (* mov dx,22Ch *)
let wait n = "\xb9" ^ w16 n ^ "\xe2\xfe"                           (* mov cx,n; loop $ *)
let quit = "\xcd\x20"

let buffer_at = 0x200

(* [prefix], then DMA 5 reading [words] at 1000:0200 — word address
   8100h, page 0 (bit 0 of the page is not used) — then 41h and B0h with
   [mode]. *)
let play16 ?(prefix = "") mode words =
  let len = List.length words - 1 in
  let phys = psp + buffer_at in
  let addr = (phys lsr 1) land 0xFFFF in
  let code =
    prefix
    ^ out_al dma2_mask 0x05 ^ out_al dma2_flip_flop 0x00 ^ out_al dma2_mode read_once
    ^ out_al dma5_address (addr land 0xff) ^ out_al dma5_address (addr lsr 8)
    ^ out_al dma5_page ((phys lsr 16) land 0xFE)
    ^ out_al dma5_count (len land 0xff) ^ out_al dma5_count (len lsr 8)
    ^ out_al dma2_mask 0x01
    ^ to_dsp ^ dsp 0x41 ^ dsp (rate lsr 8) ^ dsp (rate land 0xff)
    ^ dsp 0xB0 ^ dsp mode ^ dsp (len land 0xff) ^ dsp (len lsr 8)
    ^ wait 2000 ^ quit
  in
  code ^ String.make (buffer_at - 0x100 - String.length code) '\x90'
  ^ String.concat "" (List.map w16 words)

let play_machine ?(channels = Dos_audio.Mono) code =
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb16 () in
  Dos_machine.load_com m code;
  Dos_machine.start_audio ~channels m ~rate:host_rate;
  let n = ref 0 in
  while (not (Dos_machine.exited m)) && !n < budget do
    ignore (Dos_machine.step m);
    incr n
  done;
  check "the program ends" (Dos_machine.exited m);
  match Dos_machine.take_audio m with
  | None -> [||]
  | Some b -> Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))

let split s =
  (Array.init (Array.length s / 2) (fun i -> s.(2 * i)), Array.init (Array.length s / 2) (fun i -> s.((2 * i) + 1)))

(* The levels that hold over whole samples, runs merged, in order. *)
let plateaus s ~levels =
  Array.fold_left
    (fun acc v ->
      if List.mem v levels then match acc with x :: _ when x = v -> acc | _ -> v :: acc
      else acc)
    [] s
  |> List.rev

let level w = Dos_audio.sb_level (s16 w)

let test_machine_sound () =
  let words = [ 0x4000; 0xC000; 0x2000; 0xE000 ] in
  let levels = List.map level words in
  let mono = play_machine (play16 signed words) in
  check "16-bit mono through DMA 5" (plateaus mono ~levels = levels);
  let l, r = split (play_machine ~channels:Dos_audio.Stereo (play16 (signed lor stereo) words)) in
  check "stereo: left the first and third" (plateaus l ~levels = [ level 0x4000; level 0x2000 ]);
  check "right the second and fourth" (plateaus r ~levels = [ level 0xC000; level 0xE000 ])

let out_dx port v = "\xba" ^ w16 port ^ "\xb0" ^ byte v ^ "\xee" (* mov dx,port; mov al,v; out dx,al *)
let mixer i v = out_dx mixer_index i ^ out_dx mixer_data v

(* Level n of the CT1745 as -(31 - n) x 2 dB, out of 4096. *)
let db_gain n = Float.to_int (Float.round (4096. *. (10. ** (-.float_of_int ((31 - n) * 2) /. 20.))))
let full = 4096
let top8 = Dos_audio.sb_level ((0xFF - 0x80) lsl 8)
let scaled level n = level * db_gain n / full

(* [prefix], then 10h FFh: the last frame, left and right. *)
let direct_last prefix =
  let l, r =
    split
      (play_machine ~channels:Dos_audio.Stereo
         (prefix ^ to_dsp ^ dsp 0x10 ^ dsp 0xFF ^ wait 2000 ^ quit))
  in
  (l.(Array.length l - 1), r.(Array.length r - 1))

let opl r v = out_dx 0x388 r ^ out_dx 0x389 v

(* A tone on channel 0 after [prefix]. Outside OPL3 mode every channel
   goes to both sides. *)
let fm_tone prefix =
  prefix
  ^ opl 0x20 0x01 ^ opl 0x40 0x10 ^ opl 0x60 0xF0 ^ opl 0x80 0x77
  ^ opl 0x23 0x01 ^ opl 0x43 0x00 ^ opl 0x63 0xF0 ^ opl 0x83 0x77
  ^ opl 0xA0 0x98 ^ opl 0xB0 0x31 ^ wait 3000 ^ quit

let test_machine_volume () =
  check "at reset, as loud as the SB 2.0" (direct_last "" = (top8, top8));
  check "voice left at 20" (direct_last (mixer 0x32 (20 lsl 3)) = (scaled top8 20, top8));
  check "master right at 9 through 22h F4h"
    (direct_last (mixer 0x22 0xF4) = (top8, scaled top8 9));
  check "the MIDI volume leaves the DACs" (direct_last (mixer 0x34 0x00) = (top8, top8));
  (* the time before a write keeps the old volume *)
  let l, r =
    split
      (play_machine ~channels:Dos_audio.Stereo
         (to_dsp ^ dsp 0x10 ^ dsp 0xFF ^ wait 2000 ^ mixer 0x32 0x00 ^ wait 2000 ^ quit))
  in
  let quiet = scaled top8 0 in
  check "left: full, then -62dB from the write" (plateaus l ~levels:[ top8; quiet ] = [ top8; quiet ]);
  check "right: full throughout" (plateaus r ~levels:[ top8; quiet ] = [ top8 ]);
  let l, r = split (play_machine ~channels:Dos_audio.Stereo (fm_tone (mixer 0x34 (20 lsl 3)))) in
  check "the tone sounds on the right" (Array.exists (fun v -> abs v > 1000) r);
  let worst = ref 0 in
  Array.iteri (fun i v -> worst := max !worst (abs (v - scaled r.(i) 20))) l;
  (* each level is cut to whole units before the frame's rounding *)
  check (Printf.sprintf "MIDI left at 20: -22dB of the right, within 2 (worst %d)" !worst) (!worst <= 2);
  let l, r = split (play_machine ~channels:Dos_audio.Stereo (fm_tone (mixer 0x32 0x00))) in
  check "the voice volume leaves FM" (l = r && Array.exists (fun v -> abs v > 1000) l)

let test_snapshot_sound_off () =
  let code =
    play16
      ~prefix:(mixer 0x32 0x80 ^ mixer 0x22 0x5A ^ mixer 0x3C 0x00 ^ mixer 0x0A 0x03)
      (signed lor stereo) [ 0x4000; 0xC000; 0x2000; 0xE000; 0x1000 ]
  in
  let machine () =
    let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb16 () in
    Dos_machine.load_com m code;
    m
  in
  let on = machine () and off = machine () in
  Dos_machine.start_audio ~channels:Dos_audio.Stereo on ~rate:host_rate;
  let steps = ref 0 in
  List.iter
    (fun at ->
      while !steps < at do
        ignore (Dos_machine.step on);
        ignore (Dos_machine.step off);
        incr steps
      done;
      check (Printf.sprintf "sound so far at step %d" at) (Option.is_some (Dos_machine.take_audio on));
      check (Printf.sprintf "the same snapshot with sound on and off at step %d" at)
        (save_exn on = save_exn off))
    [ 20; 40; 60; 80; 200; 400; 1500; 4000 ]

let () =
  test_version ();
  test_16bit ();
  test_8bit ();
  test_stereo ();
  test_first_unit ();
  test_auto ();
  test_irqs ();
  test_speaker ();
  test_mixer ();
  test_record ();
  test_machine_ports ();
  test_blaster_env ();
  test_machine_sound ();
  test_machine_volume ();
  test_snapshot_sound_off ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_string "dos sound blaster 16: all passed\n"
