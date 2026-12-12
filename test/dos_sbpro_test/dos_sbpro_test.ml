(* RFC 0008 stage 2d: the Sound Blaster Pro 2. Its DSP answers 3.02; its
   CT1345 mixer reads back and scales the DACs and the FM chip; with the
   stereo switch on, its 8-bit DMA bytes go right, left, right, ...; its
   FM chip is an OPL3 at 388h-38Bh and 220h-223h; and its snapshot record
   carries the mixer, the stereo side, the first-byte mark, the ADPCM
   decoder and the OPL3's second bank. *)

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

(* ---------- the DSP and the mixer on their own ---------- *)

type rig = { sb : Dos_sb.t; dma : Dos_dma.byte Dos_dma.t; mem : Bytes.t; mutable now : int }

let rig ?(model = Dos_sb.Sb_pro2) () =
  { sb = Dos_sb.create model; dma = Dos_dma.create (); mem = Bytes.make 0x100000 '\000'; now = 1_000 }

let reset_port = 0x226
let data_port = 0x22A
let write_port = 0x22C
let status_port = 0x22E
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
let stereo = 0x02

let test_version () =
  let r = rig () in
  cmd r [ 0xE1 ];
  check "E1h: DSP 3.02" (read_answers r = [ 0x03; 0x02 ]);
  check "the model it was made as" (Dos_sb.model r.sb = Dos_sb.Sb_pro2)

(* What each register reads after a reset: the volumes DOSBox resets at
   full (7 a side, bits 4 and 0 reading 1), the rest at the Guide's 0. *)
let reset_reads =
  [ (0x00, 0x00); (0x04, 0xFF); (0x0A, 0x00); (0x0C, 0x00); (0x0E, 0x11); (0x22, 0xFF);
    (0x26, 0xFF); (0x28, 0xFF); (0x2E, 0x11); (0x30, 0x0A) ]

let test_mixer () =
  let sb2 = rig ~model:Dos_sb.Sb2 () in
  check "SB 2.0: 224h is not its port" (Dos_sb.port_in sb2.sb mixer_index = None);
  check "SB 2.0: 225h takes no write" (not (Dos_sb.port_out sb2.sb ~hz ~now:sb2.now mixer_data 0));
  let r = rig () in
  let check_reads name =
    List.iter (fun (i, v) -> check_int (Printf.sprintf "%s: %02Xh" name i) (mixer_in r i) v) reset_reads
  in
  check_reads "power-on";
  out r mixer_index 0x26;
  check_int "224h reads the index back" (inp r mixer_index) 0x26;
  List.iter
    (fun (i, w, v) ->
      mixer_out r i w;
      check_int (Printf.sprintf "%02Xh after writing %02Xh" i w) (mixer_in r i) v)
    [ (0x04, 0x00, 0x11); (0x04, 0xA4, 0xB5); (0x22, 0x5A, 0x5B); (0x0A, 0xFF, 0x06);
      (0x0C, 0x5A, 0x5A); (0x0E, 0xFF, 0x33); (0x2E, 0xEE, 0xFF) ];
  mixer_out r 0x30 0x55;
  check_int "an index with no register keeps reading 0Ah" (mixer_in r 0x30) 0x0A;
  check_int "and changes no register" (mixer_in r 0x04) 0xB5;
  dsp_reset r;
  check_int "a DSP reset leaves the mixer" (mixer_in r 0x22) 0x5B;
  mixer_out r 0x00 0x77;
  check_reads "after 00h"

(* The RFC's step: -(7 - n) x 11/3 dB, step 0 -46dB, out of 4096. *)
let db_gain n =
  let db = if n = 0 then -46. else -.(float_of_int (7 - n) *. 11. /. 3.) in
  Float.to_int (Float.round (4096. *. (10. ** (db /. 20.))))

let full = 4096

let test_gains () =
  let unity = Dos_sb.gain_unity in
  check_int "unity is full times full" unity (full * full);
  let sb2 = rig ~model:Dos_sb.Sb2 () in
  check "SB 2.0: DACs at unity" (Dos_sb.dac_gains sb2.sb = (unity, unity));
  check "SB 2.0: FM at unity" (Dos_sb.fm_gains sb2.sb = (unity, unity));
  let r = rig () in
  check "reset: DACs at unity" (Dos_sb.dac_gains r.sb = (unity, unity));
  check "reset: FM at unity" (Dos_sb.fm_gains r.sb = (unity, unity));
  check_int "step 4 is -11dB" (db_gain 4) 1154;
  for n = 0 to 7 do
    mixer_out r 0x04 ((n lsl 5) lor (7 lsl 1));
    let l, rr = Dos_sb.dac_gains r.sb in
    check_int (Printf.sprintf "voice step %d on the left" n) l (db_gain n * full);
    check_int (Printf.sprintf "voice step %d: the right stays full" n) rr unity
  done;
  mixer_out r 0x04 0xEE;
  mixer_out r 0x22 (7 lsl 5);
  check "master 7 left, 0 right: the DACs" (Dos_sb.dac_gains r.sb = (unity, db_gain 0 * full));
  check "master 7 left, 0 right: FM" (Dos_sb.fm_gains r.sb = (unity, db_gain 0 * full));
  mixer_out r 0x22 0xEE;
  mixer_out r 0x26 (4 lsl 1);
  check "FM 0 left, 4 right" (Dos_sb.fm_gains r.sb = (db_gain 0 * full, db_gain 4 * full));
  check "the FM volume leaves the DACs" (Dos_sb.dac_gains r.sb = (unity, unity));
  let told = ref [] in
  Dos_sb.on_output r.sb (fun at -> told := at :: !told);
  r.now <- r.now + 100;
  mixer_out r 0x04 0x00;
  check "a volume write tells the listener first" (!told = [ r.now ]);
  r.now <- r.now + 100;
  mixer_out r 0x00 0x00;
  check "so does a mixer reset" (List.hd !told = r.now)

(* ---------- stereo ---------- *)

let data_at = 0x10000
let tc = 0xD3

let dma_out r p v = ignore (Dos_dma.port_out r.dma p v)

(* DMA channel 1 reading [n] bytes at 1000h:0000h. *)
let setup_dma ?(mode = 0x49) r n =
  dma_out r 0x0C 0;
  dma_out r 0x0B mode;
  dma_out r 0x02 0x00;
  dma_out r 0x02 0x00;
  dma_out r 0x03 ((n - 1) land 0xFF);
  dma_out r 0x03 ((n - 1) lsr 8);
  dma_out r 0x83 0x01;
  dma_out r 0x0A 0x01

let load r bytes = List.iteri (fun i b -> Bytes.set_uint8 r.mem (data_at + i) b) bytes

(* The left and right DAC values, 0..255, at the rig's cycle. *)
let sides r =
  let l, rr, _ = Dos_sb.output_at r.sb r.now in
  check "an 8-bit sample plays at 256 times its step" (l land 0xFF = 0 && rr land 0xFF = 0);
  ((l asr 8) + 0x80, (rr asr 8) + 0x80)

(* Plays [bytes] as one block of [code] ([per_byte] samples a byte): the
   DAC values at each byte's own cycle. The block's IRQ comes with its
   last byte, whether or not that byte plays. *)
let play ?(code = 0x14) ?(per_byte = 1) r bytes =
  load r bytes;
  let n = List.length bytes in
  setup_dma r n;
  cmd r [ 0x40; tc; code; (n - 1) land 0xFF; (n - 1) lsr 8 ];
  List.mapi
    (fun i _ ->
      let irq = advance_to r (r.now + us ((256 - tc) * per_byte)) in
      check (Printf.sprintf "%02Xh: the IRQ with byte %d of %d" code (i + 1) n) (irq = (i = n - 1));
      ignore (inp r status_port);
      sides r)
    bytes

let show l =
  String.concat " " (List.map (fun (a, b) -> Printf.sprintf "%02X/%02X" a b) l)

let check_play name got want = check (Printf.sprintf "%s: %s" name (show got)) (got = want)

let test_stereo_order () =
  let r = rig () in
  cmd r [ 0xD1 ];
  mixer_out r 0x0E stereo;
  check_play "right, left, right" (play r [ 0xA0; 0xB0; 0xC0 ])
    [ (0x80, 0xA0); (0xB0, 0xA0); (0xB0, 0xC0) ];
  check_play "after an odd block the next starts left" (play r [ 0xD0; 0xE0 ])
    [ (0xD0, 0xC0); (0xD0, 0xE0) ];
  mixer_out r 0x0E 0x00;
  check_play "mono plays both and keeps the side" (play r [ 0x44 ]) [ (0x44, 0x44) ];
  mixer_out r 0x0E stereo;
  check_play "stereo again: the side it left" (play r [ 0x55; 0x66 ]) [ (0x55, 0x44); (0x55, 0x66) ];
  cmd r [ 0x10; 0x33 ];
  check "10h plays on both" (sides r = (0x33, 0x33));
  (* 74h: 4-bit ADPCM without a reference, three bytes so that a side
     moved by each would end on the other one *)
  let adpcm = play ~code:0x74 ~per_byte:2 r [ 0x12; 0x34; 0x56 ] in
  check (Printf.sprintf "ADPCM plays on both: %s" (show adpcm)) (List.for_all (fun (a, b) -> a = b) adpcm);
  match play r [ 0x77; 0x88 ] with
  | [ (first, _); second ] ->
    check "ADPCM moves no side" (first = 0x77 && second = (0x77, 0x88))
  | got -> check_play "two bytes" got []

let test_reset_side () =
  let r = rig () in
  cmd r [ 0xD1 ];
  mixer_out r 0x0E stereo;
  ignore (play r [ 0x10; 0x20; 0x30 ]);
  dsp_reset r;
  cmd r [ 0xD1 ];
  check_play "a reset sends the next byte right" (play r [ 0x40; 0x50 ]) [ (0x20, 0x40); (0x50, 0x40) ];
  dsp_reset r;
  cmd r [ 0xD1 ];
  check_play "a reset makes the next byte the first again" (play r [ 0x60 ]) [ (0x50, 0x40) ]

let test_first_byte () =
  let r = rig () in
  mixer_out r 0x0E stereo;
  dsp_reset r;
  cmd r [ 0xD1 ];
  check_play "stereo: a lone first byte after a reset does not play" (play r [ 0x11 ]) [ (0x80, 0x80) ];
  check_play "and moves no side" (play r [ 0x22; 0x33 ]) [ (0x80, 0x22); (0x33, 0x22) ];
  check_play "a later one-byte block plays" (play r [ 0x44 ]) [ (0x33, 0x44) ];
  let r = rig () in
  dsp_reset r;
  cmd r [ 0xD1 ];
  check_play "mono: the lone first byte plays" (play r [ 0x11 ]) [ (0x11, 0x11) ];
  mixer_out r 0x0E stereo;
  check_play "then a stereo stream starts right" (play r [ 0x22; 0x33 ]) [ (0x11, 0x22); (0x33, 0x22) ]

(* ---------- the SB Pro 2's record ---------- *)

(* A copy of the rig through the snapshot records of the DSP and the DMA
   controller, with its memory copied. *)
let clone r =
  let w = C.writer () in
  Dos_sb.write_state w r.sb;
  Dos_dma.write_state w r.dma;
  let c =
    { sb = Dos_sb.create (Dos_sb.model r.sb); dma = Dos_dma.create (); mem = Bytes.copy r.mem;
      now = r.now }
  in
  let rd = C.reader (C.contents w) in
  Dos_sb.read_state rd c.sb;
  Dos_dma.read_state rd c.dma;
  C.end_of_input rd;
  c

(* Steps [r] and each copy [n] times by [dt]: the IRQs agree, and so do
   the DACs at the four quarters of each step. *)
let agree name r copies ~dt n =
  for i = 1 to n do
    let at = r.now + dt in
    let irq = advance_to r at in
    ignore (inp r status_port);
    List.iteri
      (fun j c ->
        check (Printf.sprintf "%s, copy %d: IRQ at step %d" name j i) (advance_to c at = irq);
        ignore (inp c status_port);
        List.iter
          (fun k ->
            let x = at + (k * dt / 4) in
            check
              (Printf.sprintf "%s, copy %d: step %d, quarter %d" name j i k)
              (Dos_sb.output_at r.sb x = Dos_sb.output_at c.sb x))
          [ 0; 1; 2; 3 ])
      copies
  done

(* 7Dh auto-init 4-bit blocks of four bytes, the first a reference, with a
   75h block queued behind: a copy made before the first byte must take it
   as a reference; one made two bytes in must go on from the decoder, its
   row moved up twice by the codes 7, 7; both must take the queued block's
   first byte as a reference. *)
let test_adpcm_record () =
  let r = rig () in
  cmd r [ 0xD1 ];
  let auto = [ 0x40; 0x77; 0xC5; 0x7E ] and once = [ 0x90; 0x1F; 0xE2 ] in
  load r (auto @ once);
  setup_dma ~mode:0x59 r (List.length auto + List.length once);
  cmd r [ 0x40; tc; 0x48; List.length auto - 1; 0x00; 0x7D ];
  cmd r [ 0x75; List.length once - 1; 0x00 ];
  let dt = us ((256 - tc) * 2) in
  let at_start = clone r in
  agree "copied at the start" r [ at_start ] ~dt 2;
  let in_block = clone r in
  agree "ADPCM" r [ at_start; in_block ] ~dt (List.length auto + List.length once - 2)

let test_side_record () =
  let r = rig () in
  cmd r [ 0xD1 ];
  mixer_out r 0x04 0xA4;
  mixer_out r 0x0C 0x5A;
  mixer_out r 0x0E (stereo lor 0x20);
  ignore (play r [ 0x01; 0x02; 0x03 ]);
  out r mixer_index 0x26;
  let c = clone r in
  check_int "the mixer index" (inp c mixer_index) 0x26;
  List.iter
    (fun (i, _) -> check_int (Printf.sprintf "restored mixer %02Xh" i) (mixer_in c i) (mixer_in r i))
    reset_reads;
  (* the DACs are not carried: compare the side the byte goes to *)
  let left l = List.map fst l in
  check "the restored side, and a byte that is not the first after a reset"
    (left (play c [ 0x44 ]) = left (play r [ 0x44 ]));
  check_play "then both alike" (play c [ 0x55; 0x66 ]) (play r [ 0x55; 0x66 ])

(* ---------- the machine ---------- *)

let ports m = m.Dos_state.ports

let save_exn m =
  match Dos_snapshot.save m with
  | Ok s -> s
  | Error e -> failwith (Dos_snapshot.save_error_to_string e)

let snapshot_header_len = String.length "OCAML-DOS-SNAPSHOT\000" + 8 + 32 + 16

let test_opl3_ports () =
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb_pro2 () in
  let p = ports m in
  let out port v = Dos_ports.port_out p port v and inp port = Dos_ports.port_in p port in
  let reg r = Dos_opl.register (Dos_ports.opl p) r in
  check "an SB Pro 2 brings an OPL3" (Dos_opl.chip (Dos_ports.opl p) = Dos_opl.Opl3);
  List.iter (fun port -> check_int (Printf.sprintf "OPL3 status at %Xh" port) (inp port) 0x00)
    [ 0x388; 0x220; 0x228 ];
  check_int "38Ah reads no status" (inp 0x38A) 0xFF;
  out 0x38A 0x20;
  out 0x38B 0x55;
  check_int "outside OPL3 mode 38Ah selects 20h" (reg 0x20) 0x55;
  check_int "and not 120h" (reg 0x120) 0x00;
  out 0x38A 0x05;
  out 0x38B 0x01;
  check_int "105h is reached in either mode" (reg 0x105) 0x01;
  check_int "05h is not written" (reg 0x05) 0x00;
  out 0x38A 0x20;
  out 0x38B 0x66;
  check_int "in OPL3 mode 38Ah selects 120h" (reg 0x120) 0x66;
  check_int "20h keeps its value" (reg 0x20) 0x55;
  out 0x38A 0x21;
  out 0x389 0x77;
  check_int "389h writes the register 38Ah selected" (reg 0x121) 0x77;
  out 0x222 0x22;
  out 0x223 0x44;
  check_int "222h and 223h are 38Ah and 38Bh" (reg 0x122) 0x44;
  out 0x220 0x22;
  out 0x221 0x45;
  check_int "220h and 221h are 388h and 389h" (reg 0x22) 0x45;
  out 0x228 0x23;
  out 0x229 0x46;
  check_int "228h and 229h are 388h and 389h" (reg 0x23) 0x46;
  (* timer 1 at its shortest, raised *)
  out 0x388 0x02;
  out 0x389 0xFF;
  out 0x388 0x04;
  out 0x389 0x01;
  Dos_ports.set_now p 1_000_000;
  check_int "timer 1 raised, low bits 0" (inp 0x388) 0xC0;
  out 0x38A 0x04;
  out 0x38B 0x80;
  check_int "in OPL3 mode 104h is a voice register" (reg 0x104) 0x80;
  check_int "and leaves the timers" (inp 0x388) 0xC0;
  out 0x38A 0x05;
  out 0x38B 0x00;
  out 0x38A 0x04;
  out 0x38B 0x80;
  check_int "outside OPL3 mode 38Ah 04h is the timer control" (inp 0x388) 0x00;
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb2 () in
  let p = ports m in
  check "an SB 2.0 keeps the OPL2" (Dos_opl.chip (Dos_ports.opl p) = Dos_opl.Opl2);
  check_int "OPL2 status low bits 06h" (Dos_ports.port_in p 0x388) 0x06;
  check_int "SB 2.0: 220h is no FM port" (Dos_ports.port_in p 0x220) 0xFF;
  Dos_ports.port_out p 0x38A 0x20;
  Dos_ports.port_out p 0x38B 0x55;
  check_int "SB 2.0: 38Ah and 38Bh write nothing" (Dos_opl.register (Dos_ports.opl p) 0x20) 0x00

(* The payloads of a fresh SB Pro 2 machine and of one after mixer
   writes, as the core before the mixers moved into Dos_sb_mixer
   (852928ef) wrote them. A round trip would not see the save and the
   restore change their order together; these digests do. They change
   when a fresh machine's state changes on purpose (its BIOS data, say);
   then record them again from the core before the change and say why in
   the commit. *)
let fresh_pro_payload = "c13861c6b5c7463c7c5aeb616bc65491"
let mixed_pro_payload = "2dafd79bd991d6f0b4cd8aabd7d1e15e"

let payload_digest s =
  Digest.to_hex (Digest.string (String.sub s snapshot_header_len (String.length s - snapshot_header_len)))

let test_pinned_payloads () =
  let fresh = Dos_machine.create ~sound_blaster:Dos_sb.Sb_pro2 () in
  check "a fresh SB Pro 2's payload as before" (payload_digest (save_exn fresh) = fresh_pro_payload);
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb_pro2 () in
  let p = ports m in
  List.iter
    (fun (i, v) ->
      Dos_ports.port_out p 0x224 i;
      Dos_ports.port_out p 0x225 v)
    [ (0x0E, 0x22); (0x04, 0xA4); (0x22, 0x6C); (0x0C, 0xFF); (0x26, 0x00); (0x0A, 0x06) ];
  Dos_ports.port_out p 0x224 0x28;
  check "after mixer writes, the payload as before" (payload_digest (save_exn m) = mixed_pro_payload)

let test_machine_snapshot () =
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb_pro2 () in
  let p = ports m in
  let out port v = Dos_ports.port_out p port v in
  out 0x224 0x22;
  out 0x225 0x5A;
  out 0x38A 0x05;
  out 0x38B 0x01;
  out 0x38A 0x20;
  out 0x38B 0x66;
  out 0x388 0x20;
  out 0x389 0x11;
  (* a bank-1 register selected, its value still to come *)
  out 0x38A 0x40;
  let s = save_exn m in
  let none = save_exn (Dos_machine.create ()) in
  let rec first_diff i = if none.[i] <> s.[i] then i else first_diff (i + 1) in
  check_int "an SB Pro 2 writes model 2" (Char.code s.[first_diff snapshot_header_len]) 2;
  match Dos_snapshot.restore s with
  | Error e -> check ("restore: " ^ Dos_snapshot.error_to_string e) false
  | Ok r ->
    let q = ports r in
    check "restored model" (Option.map Dos_sb.model (Dos_ports.sound_blaster q) = Some Dos_sb.Sb_pro2);
    check "restored OPL3" (Dos_opl.chip (Dos_ports.opl q) = Dos_opl.Opl3);
    check "saved again, the same bytes" (save_exn r = s);
    let reg t x = Dos_opl.register (Dos_ports.opl t) x in
    List.iter
      (fun x -> check_int (Printf.sprintf "restored %03Xh" x) (reg q x) (reg p x))
      [ 0x020; 0x105; 0x120 ];
    check_int "restored master volume" (Dos_ports.port_in q 0x225) 0x5B;
    out 0x38B 0x3F;
    Dos_ports.port_out q 0x38B 0x3F;
    check_int "the latch keeps its bank" (reg q 0x140) 0x3F;
    check_int "as on the saved machine" (reg p 0x140) 0x3F

let test_blaster () =
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb_pro2 () in
  Dos_machine.load_com ~name:"game.com" m "\xCD\x20";
  let want = "COMSPEC=C:\\COMMAND.COM\000BLASTER=A220 I7 D1 T4\000\000\001\000C:\\GAME.COM\000" in
  check "an SB Pro 2 sets type 4" (Bytes.sub_string m.Dos_state.mem 0x5000 (String.length want) = want)

(* ---------- sound through the machine ---------- *)

let w16 n = Printf.sprintf "%c%c" (Char.chr (n land 0xff)) (Char.chr ((n lsr 8) land 0xff))
let byte n = String.make 1 (Char.chr n)

let rate = Dos_audio.opl2_rate
let budget = 2_000_000
let psp = 0x10000

let out_al port v = "\xb0" ^ byte v ^ "\xe6" ^ byte port        (* mov al,v; out port,al *)
let out_dx port v = "\xba" ^ w16 port ^ "\xb0" ^ byte v ^ "\xee" (* mov dx,port; mov al,v; out dx,al *)
let dsp v = "\xb0" ^ byte v ^ "\xee"                              (* mov al,v; out dx,al *)
let to_dsp = "\xba" ^ w16 0x22C                                    (* mov dx,22Ch *)
let wait n = "\xb9" ^ w16 n ^ "\xe2\xfe"                           (* mov cx,n; loop $ *)
let quit = "\xcd\x20"
let mixer i v = out_dx 0x224 i ^ out_dx 0x225 v

let buffer_at = 0x200
let time_constant = 256 - 100   (* 100 us a byte *)

(* [prefix], then DMA channel 1 reading [data] at 1000:0200 and 14h with
   its length. *)
let dma ?(prefix = "") data =
  let len = List.length data - 1 in
  let code =
    prefix
    ^ out_al 0x0A 0x05 ^ out_al 0x0C 0x00 ^ out_al 0x0B 0x49
    ^ out_al 0x02 (buffer_at land 0xff) ^ out_al 0x02 (buffer_at lsr 8)
    ^ out_al 0x83 (psp lsr 16)
    ^ out_al 0x03 (len land 0xff) ^ out_al 0x03 (len lsr 8)
    ^ out_al 0x0A 0x01
    ^ to_dsp ^ dsp 0xD1 ^ dsp 0x40 ^ dsp time_constant
    ^ dsp 0x14 ^ dsp (len land 0xff) ^ dsp (len lsr 8)
    ^ wait 2000 ^ quit
  in
  code ^ String.make (buffer_at - 0x100 - String.length code) '\x90'
  ^ String.concat "" (List.map byte data)

(* The program's sound: one array of levels for mono, left and right for
   stereo. With [every], the host takes samples every that many steps. *)
let play_machine ?(channels = Dos_audio.Mono) ?(every = 0) ~model code =
  let m = Dos_machine.create ~sound_blaster:model () in
  Dos_machine.load_com m code;
  Dos_machine.start_audio ~channels m ~rate;
  let buf = Buffer.create 65536 in
  let take () = Option.iter (Buffer.add_bytes buf) (Dos_machine.take_audio m) in
  let n = ref 0 in
  while (not (Dos_machine.exited m)) && !n < budget do
    ignore (Dos_machine.step m);
    incr n;
    if every > 0 && !n mod every = 0 then take ()
  done;
  take ();
  check "the program ends" (Dos_machine.exited m);
  let b = Buffer.to_bytes buf in
  Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))

let split s = (Array.init (Array.length s / 2) (fun i -> s.(2 * i)), Array.init (Array.length s / 2) (fun i -> s.((2 * i) + 1)))

(* The levels that hold over whole samples, runs merged, in order. *)
let plateaus s ~levels =
  Array.fold_left
    (fun acc v ->
      if List.mem v levels then match acc with x :: _ when x = v -> acc | _ -> v :: acc
      else acc)
    [] s
  |> List.rev

let level b = Dos_audio.sb_level ((b - 0x80) lsl 8)

let test_reset_sounds_as_sb2 () =
  let code = dma [ 0x08; 0x48; 0x88; 0xC8; 0xF8 ] in
  let sb2 = play_machine ~model:Dos_sb.Sb2 code and pro = play_machine ~model:Dos_sb.Sb_pro2 code in
  check "an SB Pro 2 at reset plays a mono block as the SB 2.0" (sb2 = pro && Array.length pro > 0)

let test_stereo_machine () =
  let data = [ 0xC0; 0x40; 0xE0; 0x20 ] in
  let l, r =
    split
      (play_machine ~channels:Dos_audio.Stereo ~model:Dos_sb.Sb_pro2
         (dma ~prefix:(mixer 0x0E stereo) data))
  in
  let levels = List.map level data in
  check "right: the first and third bytes" (plateaus r ~levels = [ level 0xC0; level 0xE0 ]);
  check "left: the second and fourth" (plateaus l ~levels = [ level 0x40; level 0x20 ])

(* 10h FFh with the voice volume [v]: the last frame, left and right. *)
let direct_last v =
  let l, r =
    split
      (play_machine ~channels:Dos_audio.Stereo ~model:Dos_sb.Sb_pro2
         (mixer 0x04 v ^ to_dsp ^ dsp 0xD1 ^ dsp 0x10 ^ dsp 0xFF ^ wait 2000 ^ quit))
  in
  (l.(Array.length l - 1), r.(Array.length r - 1))

let test_voice_volume () =
  let top = level 0xFF in
  check "voice 0 left, 7 right" (direct_last ((0 lsl 5) lor (7 lsl 1)) = (top * db_gain 0 / full, top));
  check "voice 4 left, 6 right"
    (direct_last ((4 lsl 5) lor (6 lsl 1)) = (top * db_gain 4 / full, top * db_gain 6 / full))

let opl r v = out_dx 0x388 r ^ out_dx 0x389 v

(* A tone on channel 0, the FM volume at [v]. Outside OPL3 mode every
   channel goes to both sides. *)
let fm_tone v =
  mixer 0x26 v
  ^ opl 0x20 0x01 ^ opl 0x40 0x10 ^ opl 0x60 0xF0 ^ opl 0x80 0x77
  ^ opl 0x23 0x01 ^ opl 0x43 0x00 ^ opl 0x63 0xF0 ^ opl 0x83 0x77
  ^ opl 0xA0 0x98 ^ opl 0xB0 0x31 ^ wait 3000 ^ quit

let test_fm_volume () =
  let l, r = split (play_machine ~channels:Dos_audio.Stereo ~model:Dos_sb.Sb_pro2 (fm_tone 0xEE)) in
  check "full FM: both sides alike" (l = r);
  check "and the tone sounds" (Array.exists (fun v -> abs v > 1000) r);
  (* [quiet] at -46dB of [loud], within 2: each level is cut to whole
     units before the frame's rounding *)
  let at_step0 name ~quiet ~loud =
    let worst = ref 0 in
    Array.iteri (fun i v -> worst := max !worst (abs (v - (loud.(i) * db_gain 0 / full)))) quiet;
    check (Printf.sprintf "%s at -46dB of the other, within 2 (worst %d)" name !worst) (!worst <= 2);
    check (name ^ ": the other side still sounds") (Array.exists (fun v -> abs v > 1000) loud)
  in
  let l, r = split (play_machine ~channels:Dos_audio.Stereo ~model:Dos_sb.Sb_pro2 (fm_tone 0x0E)) in
  at_step0 "FM 0 left" ~quiet:l ~loud:r;
  let l, r = split (play_machine ~channels:Dos_audio.Stereo ~model:Dos_sb.Sb_pro2 (fm_tone 0xE0)) in
  at_step0 "FM 0 right" ~quiet:r ~loud:l

let opl3 r v = out_dx 0x38A r ^ out_dx 0x38B v

(* OPL3 mode on, then a tone on channel 9 (the second bank's channel 0)
   sent to output A only (1C0h bit 4), written through 38Ah and 38Bh. *)
let bank1_writes =
  opl3 0x05 0x01
  ^ opl3 0x20 0x01 ^ opl3 0x40 0x10 ^ opl3 0x60 0xF0 ^ opl3 0x80 0x77
  ^ opl3 0x23 0x01 ^ opl3 0x43 0x00 ^ opl3 0x63 0xF0 ^ opl3 0x83 0x77
  ^ opl3 0xC0 0x10 ^ opl3 0xA0 0x98 ^ opl3 0xB0 0x31

let bank1_tone = bank1_writes ^ wait 3000 ^ opl3 0xB0 0x11 ^ wait 3000 ^ quit

let test_bank1_sound () =
  let whole = play_machine ~channels:Dos_audio.Stereo ~model:Dos_sb.Sb_pro2 bank1_tone in
  let l, r = split whole in
  check "channel 9 on A sounds on the left" (Array.exists (fun v -> abs v > 1000) l);
  check "and not on the right" (Array.for_all (( = ) 0) r);
  check "the same samples however often the host takes them"
    (whole = play_machine ~channels:Dos_audio.Stereo ~every:7 ~model:Dos_sb.Sb_pro2 bank1_tone)

(* The machine with sound on and off, saved at the same steps: the mixer,
   a stereo DMA block, OPL3 writes to both banks. *)
let test_snapshot_sound_off () =
  let code =
    dma ~prefix:(mixer 0x0E stereo ^ mixer 0x04 0xA4 ^ bank1_writes ^ opl 0x20 0x01)
      [ 0xC0; 0x40; 0xE0; 0x20; 0x10 ]
  in
  let machine () =
    let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb_pro2 () in
    Dos_machine.load_com m code;
    m
  in
  let on = machine () and off = machine () in
  Dos_machine.start_audio ~channels:Dos_audio.Stereo on ~rate;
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
    [ 40; 120; 160; 200; 240; 280; 400; 1500; 4000 ]

let () =
  test_version ();
  test_mixer ();
  test_gains ();
  test_stereo_order ();
  test_reset_side ();
  test_first_byte ();
  test_adpcm_record ();
  test_side_record ();
  test_opl3_ports ();
  test_machine_snapshot ();
  test_pinned_payloads ();
  test_blaster ();
  test_reset_sounds_as_sb2 ();
  test_stereo_machine ();
  test_voice_volume ();
  test_fm_volume ();
  test_bank1_sound ();
  test_snapshot_sound_off ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_string "dos sound blaster pro 2: all passed\n"
