(* RFC 0008 stage 6b: the voices inside the GF1. The voice registers
   through 3X2-3X5, the frame grid and its rate, the voice flags in 2X6
   and 8Fh, when the card asks to be woken for them, the levels, that a
   card pulled by arithmetic ends where one walked frame by frame does,
   and the record. Stage 6c: the listener's copy and the DRAM hook. *)

module C = Dos_snap_codec
module G = Dos_gus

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
let frame_hz_base = 617_400

(* registers and bits *)
let r_wave = 0x00
let r_frequency = 0x01
let r_start_high = 0x02
let r_start_low = 0x03
let r_end_high = 0x04
let r_end_low = 0x05
let r_volume = 0x09
let r_position_high = 0x0A
let r_position_low = 0x0B
let r_pan = 0x0C
let r_volume_control = 0x0D
let r_voices = 0x0E
let r_reset = 0x4C
let r_irq_source = 0x8F
let read_offset = 0x80
let running = 0x07
let irq = 0x20
let flag = 0xA0
let stopped = 0x01
let one = 0x0400
let full = 0xFFF0
let sample = 512

let out g ?(now = 0) p v = check (Printf.sprintf "%Xh taken" p) (G.port_out g ~now p v)
let inp g p = match G.port_in g p with Some v -> v | None -> failwith (Printf.sprintf "%Xh does not read" p)

let reg16 g ?now r v =
  out g G.select_port r;
  out g ?now G.data_low_port (v land 0xFF);
  out g ?now G.data_high_port (v lsr 8)

let reg8 g ?now r v =
  out g G.select_port r;
  out g ?now G.data_high_port v

let read8 g r =
  out g G.select_port r;
  inp g G.data_high_port

let read16 g r =
  out g G.select_port r;
  let low = inp g G.data_low_port in
  low lor (inp g G.data_high_port lsl 8)

let voice g v = out g G.voice_port v

let no_dma = Dos_dma.create ()
let no_mem = Bytes.create 16
let advance g now = G.advance g ~hz ~now ~dma:no_dma ~mem:no_mem
let up c ~num ~den = ((c * num) + den - 1) / den
let frame ~start ~n k = start + up k ~num:(n * hz) ~den:frame_hz_base

(* a running card, IRQs and latches on, out of reset at [at] *)
let ready ?(at = 0) () =
  let g = G.create () in
  reg8 g ~now:at r_reset running;
  g

(* voice [v] playing forward from 0 to [until] samples at [f] *)
let play g ?(now = 0) ?(control = 0) ?(f = one) ?(vol = full) ?(pan = 0) v ~until =
  voice g v;
  reg16 g ~now r_end_high ((until * sample) lsr 16);
  reg16 g ~now r_end_low ((until * sample) land 0xFFFF);
  reg16 g ~now r_frequency f;
  reg16 g ~now r_volume vol;
  reg8 g ~now r_pan pan;
  reg8 g ~now r_volume_control stopped;
  reg8 g ~now r_wave control

let position g v =
  voice g v;
  ((read16 g (read_offset + r_position_high) lsl 16) lor read16 g (read_offset + r_position_low)) / sample

let bytes_of g =
  let w = C.writer () in
  G.write_state w g;
  C.contents w

let test_routing () =
  let g = ready () in
  voice g 5;
  reg16 g r_start_low 0xABCD;
  check_int "83h: 3X4 the low byte" (out g G.select_port (read_offset + r_start_low); inp g G.data_low_port) 0xCD;
  check_int "83h: 3X5 the high byte" (inp g G.data_high_port) 0xAB;
  voice g 6;
  check_int "voice 6 has its own" (read16 g (read_offset + r_start_low)) 0;
  voice g 0x25;
  check_int "3X2 takes five bits" (read16 g (read_offset + r_start_low)) 0xABCD;
  voice g 31;
  reg16 g r_volume 0x8880;
  check_int "an inactive voice takes writes" (read16 g (read_offset + r_volume)) 0x8880;
  reg8 g r_pan 0x0C;
  check_int "8Ch" (read8 g (read_offset + r_pan)) 0x0C;
  check_int "80h: stopped from power-on" (read8 g (read_offset + r_wave)) stopped;
  (* a master reset puts the voices back *)
  reg8 g r_reset 0;
  voice g 31;
  check_int "after a reset: volume 0" (read16 g (read_offset + r_volume)) 0;
  check_int "after a reset: pan 7" (read8 g (read_offset + r_pan)) 7;
  voice g 5;
  check_int "after a reset: start 0" (read16 g (read_offset + r_start_low)) 0

let test_frames () =
  let g = G.create () in
  check_int "in reset: no frame" (G.next_frame g ~hz) max_int;
  check "in reset: frame refuses"
    (match G.frame g with () -> false | exception Invalid_argument _ -> true);
  play g 0 ~control:irq ~until:10;
  check_int "in reset a voice set to flag wakes nothing" (G.due_at g ~hz) max_int;
  reg8 g ~now:500 r_reset running;
  check_int "out of reset it wakes at its end" (G.due_at g ~hz) (frame ~start:500 ~n:14 10);
  reg8 g r_reset 0;
  let g = G.create () in
  let c0 = 1_000 in
  reg8 g ~now:c0 r_reset running;
  check_int "out of reset: the grid starts" (G.next_frame g ~hz) (frame ~start:c0 ~n:14 1);
  for _ = 1 to 999 do G.frame g done;
  check_int "frame 1000" (G.next_frame g ~hz) (frame ~start:c0 ~n:14 1_000);
  (* one second of 14 voices is 44100 frames *)
  let g = ready () in
  play g 0 ~until:100_000;
  advance g hz;
  check_int "14 voices: 44100 frames a second" (position g 0) 44_100;
  let c1 = hz + 7 in
  advance g c1;
  reg8 g ~now:c1 r_voices (32 - 1);
  check_int "0Eh starts the grid again" (G.next_frame g ~hz) (frame ~start:c1 ~n:32 1);
  advance g (c1 + hz);
  check_int "32 voices: 19293 frames a second" (position g 0) (44_100 + 19_293);
  reg8 g ~now:(c1 + hz) r_voices 0;
  check_int "fewer than 14 is 14" (G.next_frame g ~hz) (frame ~start:(c1 + hz) ~n:14 1);
  (* the same count again leaves the grid: a program writing 0Eh more
     often than a frame does not hold the voices still *)
  let c2 = c1 + hz in
  let c = ref c2 in
  while !c < c2 + (hz / 10) do
    c := !c + 50;
    advance g !c;
    reg8 g ~now:!c r_voices 13
  done;
  check_int "0Eh rewritten every 50 cycles: the grid holds" (G.next_frame g ~hz)
    (frame ~start:c2 ~n:14 (((!c - c2) * frame_hz_base / (14 * hz)) + 1));
  check_int "and the voice moved a tenth of a second" (position g 0) (44_100 + 19_293 + 4_410);
  (* 4Ch bit 0 stops the voices; the grid starts where it lets go *)
  reg8 g r_reset 0;
  check_int "reset: no frame" (G.next_frame g ~hz) max_int;
  reg8 g ~now:5_000_000 r_reset running;
  check_int "out of reset again" (G.next_frame g ~hz) (frame ~start:5_000_000 ~n:14 1);
  (* a running GF1 written 4Ch again keeps its grid *)
  reg8 g ~now:6_000_000 r_reset 0x05;
  check_int "4Ch 05h keeps the grid" (G.next_frame g ~hz) (frame ~start:5_000_000 ~n:14 1)

let test_voice_irq () =
  let g = ready () in
  play g 3 ~control:irq ~until:100;
  play g 9 ~control:irq ~until:50;
  let at50 = frame ~start:0 ~n:14 50 in
  check_int "due at voice 9's end" (G.due_at g ~hz) at50;
  advance g (at50 - 1);
  check_int "a cycle early: nothing" (inp g G.irq_status_port) 0;
  advance g at50;
  check_int "2X6 bit 5" (inp g G.irq_status_port) 0x20;
  check "the line" (G.irq_line g);
  check_int "next: voice 3's end" (G.due_at g ~hz) (frame ~start:0 ~n:14 100);
  out g G.select_port r_irq_source;
  check_int "3X4 of 8Fh" (inp g G.data_low_port) 0;
  check_int "8Fh: voice 9's wave" (inp g G.data_high_port) (0x40 lor 0x20 lor 9);
  check_int "2X6 clear" (inp g G.irq_status_port) 0;
  check "the line falls" (not (G.irq_line g));
  advance g (G.due_at g ~hz);
  check_int "8Fh: voice 3" (read8 g r_irq_source) (0x40 lor 0x20 lor 3);
  check_int "8Fh: none, last voice 3" (read8 g r_irq_source) (0xE0 lor 3);
  check_int "no voice is due" (G.due_at g ~hz) max_int;
  (* round robin from the voice named last *)
  List.iter (fun v -> voice g v; reg8 g r_wave flag) [ 2; 5; 9 ];
  check_int "from 3: 5" (read8 g r_irq_source) (0x40 lor 0x20 lor 5);
  check_int "then 9" (read8 g r_irq_source) (0x40 lor 0x20 lor 9);
  check_int "round to 2" (read8 g r_irq_source) (0x40 lor 0x20 lor 2);
  (* flagged voices take turns: one flagged again waits for the others *)
  List.iter (fun v -> voice g v; reg8 g r_wave flag) [ 3; 9 ];
  check_int "turns: 3" (read8 g r_irq_source) (0x40 lor 0x20 lor 3);
  voice g 3;
  reg8 g r_wave flag;
  check_int "turns: 9 before 3 again" (read8 g r_irq_source) (0x40 lor 0x20 lor 9);
  check_int "turns: then 3" (read8 g r_irq_source) (0x40 lor 0x20 lor 3);
  check_int "turns: none, last 3" (read8 g r_irq_source) (0xE0 lor 3);
  voice g 2;
  reg8 g r_wave flag;
  check_int "turns: 2 from 3 round" (read8 g r_irq_source) (0x40 lor 0x20 lor 2);
  voice g 4;
  reg8 g r_volume_control flag;
  reg8 g r_wave flag;
  check_int "2X6 bits 5 and 6" (inp g G.irq_status_port) 0x60;
  check_int "both flags: bits 6 and 7 clear" (read8 g r_irq_source) (0x20 lor 4);
  voice g 7;
  reg8 g r_volume_control flag;
  check_int "a volume flag: bit 6 clear" (read8 g r_irq_source) (0x80 lor 0x20 lor 7);
  (* an inactive voice's flag waits for it to be active *)
  voice g 20;
  reg8 g r_wave flag;
  check_int "voice 20 of 14: no 2X6" (inp g G.irq_status_port) 0;
  check_int "nor 8Fh" (read8 g r_irq_source) (0xE0 lor 7);
  reg8 g r_voices (32 - 1);
  check_int "32 active: 2X6" (inp g G.irq_status_port) 0x20;
  check_int "and 8Fh" (read8 g r_irq_source) (0x40 lor 0x20 lor 20);
  (* 4Ch bit 2 gates the line, not the status *)
  voice g 1;
  reg8 g r_wave flag;
  reg8 g r_reset 0x03;
  check_int "4Ch 03h: 2X6 still" (inp g G.irq_status_port) 0x20;
  check "but no line" (not (G.irq_line g));
  (* a ramp's end is due too *)
  let g = ready () in
  voice g 0;
  reg8 g 0x07 0x10;
  reg8 g 0x08 0x20;
  reg8 g 0x06 0x3F;
  reg16 g r_volume 0x1000;
  reg8 g r_volume_control irq;
  check_int "the ramp's end: frame 5" (G.due_at g ~hz) (frame ~start:0 ~n:14 5);
  advance g (G.due_at g ~hz);
  check_int "2X6 bit 6" (inp g G.irq_status_port) 0x40;
  (* walked frame by frame, the card renews its 2X6 bits and wake-up as
     it goes *)
  let g = ready () in
  play g 3 ~control:irq ~until:100;
  play g 9 ~control:irq ~until:50;
  for _ = 1 to 50 do G.frame g done;
  check_int "walked: 2X6 bit 5 at frame 50" (inp g G.irq_status_port) 0x20;
  check_int "walked: next wake-up voice 3's end" (G.due_at g ~hz) (frame ~start:0 ~n:14 100)

let test_render () =
  let g = ready () in
  (* the sample: 40h, 40h, ... in DRAM *)
  for a = 0 to 3 do
    reg16 g 0x43 a;
    reg8 g 0x44 0;
    out g G.dram_port 0x40
  done;
  play g 0 ~until:100;
  check "full volume, left" (G.level g = (0x4000, 0));
  G.frame g;
  play g 1 ~until:100 ~pan:15;
  check "two voices sum" (G.level g = (0x4000, 0x4000));
  G.frame g;
  reg8 g r_reset 0x05;
  check "the DACs off: not sounding" (not (G.sounding g));
  check "the DACs off: silence" (G.level g = (0, 0));
  G.frame g;
  check_int "the voices still move" (position g 0) 3;
  reg8 g r_reset running;
  check "sounding again" (G.sounding g);
  reg8 g r_voices (15 - 1);
  play g 14 ~until:100 ~pan:15;
  check "a 15th voice once active" (G.level g = (0x4000, 0x8000));
  (* the level moves with the DRAM under a voice, between frames too *)
  voice g 0;
  reg16 g r_position_low 0;
  reg16 g 0x43 0;
  out g G.dram_port 0x20;
  check "a DRAM byte under voices 0 and 14 changes the level" (G.level g = (0x2000, 0x6000));
  reg8 g r_reset 0;
  check "in reset: silence" (G.level g = (0, 0) && not (G.sounding g))

(* The listener's copy: pulled to its cycle, the DRAM shared, the DMA and
   timers stopped; the card itself untouched. The hook sees each DRAM
   write's cycle before the byte changes. *)
let test_listen () =
  let g = ready () in
  play g 0 ~until:1000;
  let card = bytes_of g in
  let l = G.listen g ~hz ~cycle:(frame ~start:0 ~n:14 10) in
  check "the card untouched" (bytes_of g = card);
  check_int "the copy at frame 10" (position l 0) 10;
  check_int "its next frame" (G.next_frame l ~hz) (frame ~start:0 ~n:14 11);
  let l9 = G.listen g ~hz ~cycle:(frame ~start:0 ~n:14 10 - 1) in
  check_int "a cycle before: frame 9" (position l9 0) 9;
  reg16 g 0x43 10;
  out g G.dram_port 0x7F;
  check "the card's DRAM write reaches the copy" (G.level l = (0x7F00, 0));
  (* hooks *)
  let seen = ref [] in
  let record what = G.on_dram_write g (fun at -> seen := (what, at, G.dram_byte g 0x1000) :: !seen) in
  record "3X7";
  reg16 g 0x43 0x1000;
  out g ~now:777 G.dram_port 0x55;
  check "3X7: before the byte, at its cycle" (!seen = [ ("3X7", 777, 0) ]);
  seen := [];
  let mem = Bytes.make 0x100000 '\x11' in
  let dma = Dos_dma.create () in
  let o p v = ignore (Dos_dma.port_out dma p v) in
  List.iter (fun (p, v) -> o p v)
    [ (0x0C, 0); (0x06, 0); (0x06, 0); (0x82, 2); (0x07, 1); (0x07, 0); (0x0B, 0x4B); (0x0A, 0x03) ];
  reg16 g 0x42 (0x1000 lsr 4);
  reg8 g ~now:5_000 0x41 0x01;
  G.advance g ~hz ~now:6_000 ~dma ~mem;
  let slot k = 5_000 + up k ~num:hz ~den:650_000 in
  check "DMA: each unit at its slot, before its byte"
    (List.rev !seen = [ ("3X7", slot 1, 0x55); ("3X7", slot 2, 0x11) ]);
  (* the copy's DMA is stopped: pulling it writes nothing *)
  let g = ready () in
  reg16 g 0x42 (0x1000 lsr 4);
  reg8 g 0x41 0x01;
  let l = G.listen g ~hz ~cycle:0 in
  let dma = Dos_dma.create () in
  List.iter (fun (p, v) -> ignore (Dos_dma.port_out dma p v))
    [ (0x0C, 0); (0x06, 0); (0x06, 0); (0x82, 2); (0x07, 1); (0x07, 0); (0x0B, 0x4B); (0x0A, 0x03) ];
  G.advance l ~hz ~now:6_000 ~dma ~mem;
  check "the copy's DMA moves no byte" (G.dram_byte g 0x1000 = 0 && G.due_at l ~hz = max_int)

(* several voices looping, ramping, rolling and flagging *)
let program g =
  play g 0 ~control:(0x08 lor irq) ~f:0x0C00 ~until:37;
  play g 1 ~control:(0x18 lor irq) ~f:0x0333 ~until:11;
  play g 2 ~control:irq ~f:0x0105 ~until:300;
  voice g 2;
  reg8 g r_volume_control 0x04;
  play g 3 ~control:0x40 ~f:0x0800 ~until:5;
  voice g 3;
  reg16 g r_position_high 0;
  reg16 g r_position_low (900 * sample land 0xFFFF);
  voice g 4;
  reg8 g 0x07 0x10;
  reg8 g 0x08 0xE0;
  reg8 g 0x06 0x45;
  reg16 g r_volume 0x1000;
  reg8 g r_volume_control (0x18 lor irq)

let test_pull_equals_walk () =
  let until = 3 * hz in
  let reads = [ hz / 3; hz; 2 * hz ] in
  let pulled = ready () and walked = ready () and once = ready () in
  List.iter program [ pulled; walked; once ];
  let st = Random.State.make [| 6; 6 |] in
  let c = ref 0 in
  let reads_left = ref reads in
  while !c < until do
    let next = min until (!c + 1 + Random.State.int st 40_000) in
    let next = match !reads_left with r :: _ when r <= next -> r | _ -> next in
    G.advance pulled ~hz ~now:next ~dma:no_dma ~mem:no_mem;
    while G.next_frame walked ~hz <= next do G.frame walked done;
    (match !reads_left with
     | r :: rest when r = next ->
       reads_left := rest;
       let a = read8 pulled r_irq_source and b = read8 walked r_irq_source in
       check_int (Printf.sprintf "8Fh at %d" r) a b;
       (* [once] reads at the same cycles, pulled only there *)
       advance once r;
       check_int (Printf.sprintf "8Fh pulled once at %d" r) (read8 once r_irq_source) a
     | _ -> ());
    c := next
  done;
  advance once until;
  check "pulled by arithmetic and walked frame by frame: the same card" (bytes_of pulled = bytes_of walked);
  check "pulled seldom: the same card" (bytes_of once = bytes_of pulled);
  check "the voices moved" (position pulled 2 > 0)

(* A guest that fills all 32 voices with corners (limits equal, loops both
   ways, increments 0 and the largest, rollover with its flag on) cannot
   stall the machine: ten seconds pull a second at a time, and after every
   advance the next event lies after [now], so the step loop moves on. *)
let test_guest_corners () =
  let g = ready () in
  reg8 g r_voices (32 - 1);
  for v = 0 to 31 do
    voice g v;
    let p = if v land 1 = 0 then 0 else 77 * sample in
    reg16 g r_start_high (p lsr 16);
    reg16 g r_start_low (p land 0xFFFF);
    reg16 g r_end_high (p lsr 16);
    reg16 g r_end_low (p land 0xFFFF);
    reg16 g r_position_high (p lsr 16);
    reg16 g r_position_low (p land 0xFFFF);
    reg16 g r_frequency (if v land 2 = 0 then 0 else 0xFFFE);
    reg8 g 0x07 0x40;
    reg8 g 0x08 0x40;
    reg8 g 0x06 (if v land 4 = 0 then 0 else 0xFF);
    reg16 g r_volume 0x4000;
    reg8 g r_volume_control (if v land 8 = 0 then 0x18 else 0x04 lor irq);
    reg8 g r_wave (if v land 16 = 0 then 0x18 lor irq else irq)
  done;
  let now = ref 0 in
  for second = 1 to 10 do
    now := second * hz;
    advance g !now;
    check (Printf.sprintf "second %d: the next event is ahead" second) (G.due_at g ~hz > !now);
    ignore (read8 g r_irq_source)
  done;
  for _ = 1 to 1_000 do
    let due = G.due_at g ~hz in
    check "a due event lies ahead" (due > !now);
    if due < max_int then begin
      now := due;
      advance g due;
      ignore (read8 g r_irq_source)
    end
  done

(* The cached 2X6 voice bits and wake-up frame are not in the record:
   a card rebuilt from its record works them out afresh, so after every
   operation the live card must agree with it. Random register writes,
   voice counts, resets, 8Fh reads and pulls. *)
let test_cache () =
  let st = Random.State.make [| 6; 3 |] in
  let int n = Random.State.int st n in
  let g = ready () in
  let now = ref 0 in
  let agrees what =
    let r = G.read_state (C.reader (bytes_of g)) in
    if G.due_at r ~hz <> G.due_at g ~hz || inp r G.irq_status_port <> inp g G.irq_status_port
       || G.irq_line r <> G.irq_line g
    then check (Printf.sprintf "the cache after %s at %d" what !now) false
  in
  for _ = 1 to 3_000 do
    (match int 8 with
     | 0 | 1 ->
       voice g (int 32);
       let r = int 14 in
       let v = if r = r_wave || r = r_volume_control then int 0x100 lsl 8 else int 0x10000 in
       reg16 g ~now:!now r (if r = r_end_high || r = r_start_high || r = r_position_high then v land 0x3 else v);
       agrees "a voice write"
     | 2 -> ignore (read8 g r_irq_source); agrees "8Fh"
     | 3 -> reg8 g ~now:!now r_voices (int 32); agrees "0Eh"
     | 4 -> reg8 g ~now:!now r_reset (List.nth [ 0; 1; 3; 7 ] (int 4)); agrees "4Ch"
     | _ ->
       now := !now + 1 + int 20_000;
       advance g !now;
       agrees "a pull")
  done

(* record offsets *)
let at_frame_start = 101
let at_frames = at_frame_start + 8
let at_irq_voice = at_frames + 8

let read s = G.read_state (C.reader s)
let invalid s = match read s with _ -> false | exception C.Invalid _ -> true
let set_u8 s i v = let b = Bytes.of_string s in Bytes.set_uint8 b i v; Bytes.to_string b
let set_int s i v = let b = Bytes.of_string s in Bytes.set_int64_be b i (Int64.of_int v); Bytes.to_string b

let test_state () =
  let c0 = 777 in
  let g = ready ~at:c0 () in
  program g;
  let now = c0 + (hz / 5) in
  advance g now;
  let s = bytes_of g in
  let back = read s in
  check "round trip" (bytes_of back = s);
  check_int "the same wake-up" (G.due_at back ~hz) (G.due_at g ~hz);
  check_int "the same next frame" (G.next_frame back ~hz) (G.next_frame g ~hz);
  check_int "the same 2X6" (inp back G.irq_status_port) (inp g G.irq_status_port);
  advance g (now + hz);
  advance back (now + hz);
  check "and runs on the same" (bytes_of back = bytes_of g);
  check "the frames are in time" (G.in_time g ~hz ~cycle:(now + hz));
  let frames = Int64.to_int (String.get_int64_be s at_frames) in
  check_int "the frames' count where the offsets say" frames
    ((now - c0) * frame_hz_base / (14 * hz));
  check "a frame past the cycle" (not (G.in_time (read (set_int s at_frames (frames + 1))) ~hz ~cycle:now));
  check "the frames up to it" (G.in_time (read s) ~hz ~cycle:now);
  check "a grid started after the cycle" (not (G.in_time (read s) ~hz ~cycle:(c0 - 1)));
  let fresh = bytes_of (ready ~at:c0 ()) in
  check "a grid just started is in time at its cycle" (G.in_time (read fresh) ~hz ~cycle:c0);
  check "but not a cycle before" (not (G.in_time (read fresh) ~hz ~cycle:(c0 - 1)));
  check "2^56 frames" (not (G.in_time (read (set_int s at_frames (1 lsl 56))) ~hz ~cycle:now));
  check "8Fh's voice 32 is refused" (invalid (set_u8 s at_irq_voice 32));
  reg8 g r_reset 0;
  check "in reset the grid is not counted" (G.in_time (read (bytes_of g)) ~hz ~cycle:0)

let () =
  test_routing ();
  test_frames ();
  test_voice_irq ();
  test_render ();
  test_listen ();
  test_pull_equals_walk ();
  test_guest_corners ();
  test_cache ();
  test_state ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n" !failed;
    exit 1
  end;
  print_endline "dos gus frames: all passed"
