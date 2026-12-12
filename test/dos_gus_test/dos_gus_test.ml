(* RFC 0008 stage 6a: the GUS's GF1 on its own (the voices: stage 6b; in
   the machine: stage 6c). The registers through 3X3-3X5, DRAM peek and
   poke as a probe does them, the master reset, the timers' expiries to
   the cycle, the DRAM DMA upload from channel 3, the IRQ line's gates,
   and the device record. *)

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

(* registers *)
let r_voices = 0x0E
let r_voices_read = 0x8E
let r_dma = 0x41
let r_dma_address = 0x42
let r_dram_low = 0x43
let r_dram_high = 0x44
let r_timers = 0x45
let r_count1 = 0x46
let r_count2 = 0x47
let r_sampling = 0x49
let r_reset = 0x4C
let r_irq_source = 0x8F
let running = 0x07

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

let poke g a v =
  reg16 g r_dram_low (a land 0xFFFF);
  reg8 g r_dram_high (a lsr 16);
  out g G.dram_port v

let peek g a =
  reg16 g r_dram_low (a land 0xFFFF);
  reg8 g r_dram_high (a lsr 16);
  inp g G.dram_port

(* a card past its probe: running, IRQs on, latches on *)
let ready () =
  let g = G.create () in
  reg8 g r_reset running;
  out g G.mix_port 0x08;
  g

let no_dma = Dos_dma.create ()
let no_mem = Bytes.create 16
let advance g now = G.advance g ~hz ~now ~dma:no_dma ~mem:no_mem

(* [c * num / den] rounded up, the cycle grid's arithmetic *)
let up c ~num ~den = ((c * num) + den - 1) / den

(* ---------- power-on, probe, reset ---------- *)

let test_power_on () =
  let g = G.create () in
  check_int "2X6" (inp g G.irq_status_port) 0;
  check_int "2X8" (inp g G.timer_control_port) 0;
  check_int "4Ch: held in reset" (read8 g r_reset) 0;
  check_int "8Eh: 14 voices" (read8 g r_voices_read) 0xCD;
  check_int "41h" (read8 g r_dma) 0;
  check_int "45h" (read8 g r_timers) 0;
  check_int "43h does not read: 3X5" (read8 g r_dram_low) 0xFF;
  check_int "43h does not read: 3X4" (inp g G.data_low_port) 0xFF;
  check_int "8Fh with no voice flag: E0h and voice 0" (read8 g r_irq_source) 0xE0;
  check "2X0 does not read" (G.port_in g G.mix_port = None);
  check "2X9 does not read" (G.port_in g G.timer_data_port = None);
  check "2XB is not taken" (not (G.port_out g ~now:0 (G.base_port + 0xB) 0x12));
  check "MIDI 3X0 is not taken" (G.port_in g (G.base_port + 0x100) = None);
  check "the DRAM is zero" (List.for_all (fun a -> G.dram_byte g a = 0) [ 0; 1; 0x7FFFF; 0xFFFFF ]);
  check "no IRQ" (not (G.irq_line g));
  check_int "nothing runs" (G.due_at g ~hz) max_int;
  (* the board comes up with its latches on: 4Ch alone opens the line *)
  reg8 g r_reset running;
  reg8 g r_count1 0xFF;
  reg8 g r_timers 0x04;
  out g G.timer_control_port 0x04;
  out g G.timer_data_port 0x01;
  advance g (G.due_at g ~hz);
  check "power-on latches: the line" (G.irq_line g)

let test_probe () =
  let g = G.create () in
  (* the SDK's probe: a reset pulse, then poke two bytes and peek the
     first *)
  reg8 g r_reset 0;
  reg8 g r_reset 1;
  poke g 0 0xAA;
  poke g 1 0x55;
  check_int "peek 0" (peek g 0) 0xAA;
  check_int "peek 1" (peek g 1) 0x55;
  (* a DRAM sizing pass: four 256KB banks, each its own *)
  let banks = [ 0; 0x40000; 0x80000; 0xC0000 ] in
  List.iteri (fun i a -> poke g a (0x10 + i)) banks;
  List.iteri (fun i a -> check_int (Printf.sprintf "bank %Xh" a) (peek g a) (0x10 + i)) banks;
  poke g 0xFFFFF 0x3C;
  check_int "the top byte" (G.dram_byte g 0xFFFFF) 0x3C;
  reg8 g r_dram_high 0xF7;
  out g G.dram_port 0x5A;
  check_int "44h takes its low four bits" (G.dram_byte g 0x7FFFF) 0x5A;
  (* 3X4 alone only latches; 3X5 writes both bytes *)
  reg16 g r_dram_low 0x0010;
  reg8 g r_dram_high 0;
  out g G.select_port r_dram_low;
  out g G.data_low_port 0x20;
  out g G.dram_port 0x99;
  check_int "a lone 3X4 byte changes nothing" (G.dram_byte g 0x10) 0x99;
  out g G.data_high_port 0x12;
  out g G.dram_port 0x77;
  check_int "3X5 writes the latched low byte with it" (G.dram_byte g 0x1220) 0x77;
  out g G.data_low_port 0x56;
  out g G.select_port r_dram_low;
  out g G.data_high_port 0x12;
  out g G.dram_port 0x66;
  check_int "selecting a register empties the latch" (G.dram_byte g 0x1200) 0x66;
  out g G.voice_port 0x25;
  check_int "3X2 keeps five bits" (inp g G.voice_port) 0x05;
  check_int "3X3 reads back" (inp g G.select_port) r_dram_low

let test_reset () =
  let g = ready () in
  poke g 0x1234 0x42;
  reg8 g r_timers 0x0C;
  reg8 g r_count1 0x80;
  reg8 g r_sampling 0x47;
  reg8 g r_voices 0xDF;
  check_int "8Eh: 32 voices" (read8 g r_voices_read) 0xDF;
  check_int "49h hides bit 6" (read8 g r_sampling) 0x07;
  out g G.timer_control_port 0x04;
  out g ~now:100 G.timer_data_port 0x01;
  reg8 g ~now:100 r_dma 0x01;
  check "running" (G.due_at g ~hz < max_int);
  reg8 g r_reset 0;
  check_int "4Ch after the reset" (read8 g r_reset) 0;
  check_int "45h cleared" (read8 g r_timers) 0;
  check_int "8Eh back to 14" (read8 g r_voices_read) 0xCD;
  check_int "49h cleared" (read8 g r_sampling) 0;
  check_int "timers and DMA stopped" (G.due_at g ~hz) max_int;
  check_int "the DRAM keeps its bytes" (G.dram_byte g 0x1234) 0x42;
  out g G.dram_port 0x24;
  check_int "the DRAM address back to 0" (G.dram_byte g 0) 0x24;
  reg8 g r_reset 0x0F;
  check_int "4Ch keeps three bits" (read8 g r_reset) running;
  reg8 g r_voices 0x05;
  check_int "fewer than 14 voices are 14" (read8 g r_voices_read) 0xCD;
  reg8 g r_timers 0x0C;
  reg8 g r_reset 0x01;
  check_int "4Ch 01h: running, no reset" (read8 g r_timers) 0x0C;
  reg8 g r_reset 0x06;
  check_int "4Ch 06h: bit 0 low resets" (read8 g r_timers) 0

(* ---------- timers ---------- *)

let expiry ~start ~us k = start + up k ~num:(us * hz) ~den:1_000_000

let test_timers () =
  let g = ready () in
  let start = 1_000 in
  reg8 g r_count1 0xF0;
  reg8 g r_timers 0x04;
  out g G.timer_control_port 0x04;
  out g ~now:start G.timer_data_port 0x01;
  let at k = expiry ~start ~us:80 (16 * k) in
  check_int "timer 1: 16 ticks of 80us" (G.due_at g ~hz) (at 1);
  advance g (at 1 - 1);
  check_int "a cycle before: nothing" (inp g G.timer_control_port) 0;
  advance g (at 1);
  check_int "expired: 2X8" (inp g G.timer_control_port) 0xC0;
  check_int "expired: 2X6" (inp g G.irq_status_port) 0x04;
  check "the IRQ line" (G.irq_line g);
  let drift = ref 0 in
  for k = 2 to 5_000 do
    if G.due_at g ~hz <> at k then incr drift;
    advance g (at k)
  done;
  check_int "5000 expiries on the grid" !drift 0;
  reg8 g r_timers 0;
  check_int "45h off clears 2X6" (inp g G.irq_status_port) 0;
  check "the line falls" (not (G.irq_line g));
  check_int "2X8 keeps its flags" (inp g G.timer_control_port) 0xC0;
  reg8 g r_timers 0x04;
  advance g (at 5_001);
  check "the line again" (G.irq_line g);
  out g G.timer_data_port 0x80;
  check_int "2X9 bit 7 clears the flags" (inp g G.timer_control_port) 0;
  check_int "and the timer IRQ" (inp g G.irq_status_port) 0;
  check "the line falls" (not (G.irq_line g));
  reg8 g r_timers 0;
  check_int "and the timer runs on" (G.due_at g ~hz) (at 5_002);
  (* a new count waits for the next expiry *)
  reg8 g r_count1 0xFE;
  check_int "this period keeps its 16 ticks" (G.due_at g ~hz) (at 5_002);
  advance g (at 5_002);
  check_int "the next is 2 ticks" (G.due_at g ~hz) (expiry ~start ~us:80 ((16 * 5_002) + 2));
  (* masked: no flag, the IRQ still comes *)
  reg8 g r_timers 0x04;
  out g G.timer_data_port 0x80;
  out g ~now:(at 5_002) G.timer_data_port 0x41;
  advance g (G.due_at g ~hz);
  check_int "masked: no 2X8 flag" (inp g G.timer_control_port) 0;
  check_int "masked: 2X6 still" (inp g G.irq_status_port) 0x04;
  (* without 45h's bit the timer expires and asks for nothing *)
  reg8 g r_timers 0;
  out g G.timer_data_port 0x01;
  advance g (G.due_at g ~hz);
  check_int "45h off: the 2X8 flag" (inp g G.timer_control_port) 0xC0;
  check_int "45h off: no 2X6 bit" (inp g G.irq_status_port) 0;
  (* stopped *)
  out g G.timer_data_port 0x00;
  check_int "stopped" (G.due_at g ~hz) max_int;
  (* timer 2, started later, on its own grid *)
  let g = ready () in
  reg8 g r_count2 0x00;
  reg8 g r_timers 0x08;
  out g G.timer_control_port 0x04;
  out g ~now:777 G.timer_data_port 0x02;
  let at2 = expiry ~start:777 ~us:320 256 in
  check_int "timer 2: 256 ticks of 320us" (G.due_at g ~hz) at2;
  advance g at2;
  check_int "timer 2: 2X8" (inp g G.timer_control_port) 0xA0;
  check_int "timer 2: 2X6" (inp g G.irq_status_port) 0x08;
  (* 2X9 needs 04h in the 2X8 latch *)
  let g = ready () in
  out g G.timer_control_port 0x02;
  out g G.timer_data_port 0x03;
  check_int "2X9 without 04h does nothing" (G.due_at g ~hz) max_int;
  out g G.timer_control_port 0x04;
  out g ~now:5 G.timer_data_port 0x01;
  out g ~now:900 G.timer_data_port 0x01;
  check_int "starting a running timer keeps its start" (G.due_at g ~hz) (expiry ~start:5 ~us:80 256)

let test_irq_gates () =
  let fire ~mix ~reset =
    let g = G.create () in
    reg8 g r_reset reset;
    out g G.mix_port mix;
    reg8 g r_count1 0xFF;
    reg8 g r_timers 0x04;
    out g G.timer_control_port 0x04;
    out g G.timer_data_port 0x01;
    advance g (G.due_at g ~hz);
    (inp g G.irq_status_port, G.irq_line g)
  in
  check "latches and 4Ch bit 2: the line" (fire ~mix:0x08 ~reset:running = (0x04, true));
  check "no latches: status, no line" (fire ~mix:0x00 ~reset:running = (0x04, false));
  check "no 4Ch bit 2: status, no line" (fire ~mix:0x08 ~reset:0x03 = (0x04, false))

(* ---------- DMA ---------- *)

(* channel 3 at [addr] for [n] bytes, [mode] 48h (read: memory to card) or
   44h (write), masked unless [unmask] *)
let program dma ~addr ~n ?(mode = 0x48) ?(unmask = true) () =
  let o p v = ignore (Dos_dma.port_out dma p v) in
  o 0x0C 0;
  o 0x06 (addr land 0xFF);
  o 0x06 ((addr lsr 8) land 0xFF);
  o 0x82 (addr lsr 16);
  o 0x07 ((n - 1) land 0xFF);
  o 0x07 ((n - 1) lsr 8);
  o 0x0B (mode lor 3);
  o 0x0A (if unmask then 0x03 else 0x07)

let slot ~start ~div k = start + up k ~num:(div * hz) ~den:650_000

let test_dma () =
  let mem = Bytes.init 0x100000 (fun i -> Char.chr ((i * 7) land 0xFF)) in
  let src = 0x12340 in
  let byte i = (src + i) * 7 land 0xFF in
  let upload ?(control = 0x21) ?(n = 100) ?mode ?unmask ?(dram = 0x1000) ~start () =
    let g = ready () in
    let dma = Dos_dma.create () in
    program dma ~addr:src ~n ?mode ?unmask ();
    reg16 g r_dma_address dram;
    reg8 g ~now:start r_dma control;
    (g, dma)
  in
  let go (g, dma) now = G.advance g ~hz ~now ~dma ~mem in
  let start = 5_000 in
  let ((g, _) as card) = upload ~start () in
  check_int "the first byte's slot" (G.due_at g ~hz) (slot ~start ~div:1 1);
  go card (slot ~start ~div:1 50);
  check "50 slots: 50 bytes"
    (List.for_all (fun i -> G.dram_byte g (0x10000 + i) = byte i) (List.init 50 Fun.id)
     && G.dram_byte g (0x10000 + 50) = 0);
  check_int "not done yet" (read8 g r_dma) 0x21;
  go card (slot ~start ~div:1 100);
  check "100 bytes" (List.for_all (fun i -> G.dram_byte g (0x10000 + i) = byte i) (List.init 100 Fun.id));
  check_int "done: nothing more" (G.due_at g ~hz) max_int;
  check_int "2X6 bit 7" (inp g G.irq_status_port) 0x80;
  check "the IRQ line" (G.irq_line g);
  out g G.select_port r_dma;
  check_int "3X4 reads 41h's low byte" (inp g G.data_low_port) 0;
  check_int "and leaves the flag" (inp g G.irq_status_port) 0x80;
  check_int "41h: the terminal count flag" (inp g G.data_high_port) 0x61;
  check_int "read once, gone" (read8 g r_dma) 0x21;
  check_int "2X6 cleared" (inp g G.irq_status_port) 0;
  check "the line falls" (not (G.irq_line g));
  (* a new upload starts without the last one's flag *)
  let ((g, dma) as card) = upload ~n:4 ~start () in
  go card (slot ~start ~div:1 4);
  program dma ~addr:src ~n:4 ();
  reg8 g ~now:(slot ~start ~div:1 4) r_dma 0x21;
  out g G.select_port r_dma;
  check_int "writing 41h takes the flag down" (inp g G.data_high_port) 0x21;
  (* without 41h bit 5 the flag sets, the IRQ does not *)
  let ((g, _) as card) = upload ~control:0x01 ~n:4 ~start () in
  go card (slot ~start ~div:1 4);
  check_int "no IRQ asked: no 2X6 bit" (inp g G.irq_status_port) 0;
  check_int "the flag still sets" (read8 g r_dma) 0x41;
  (* the address carries on into the next transfer *)
  let ((g, dma) as card) = upload ~control:0x01 ~n:4 ~start () in
  go card (slot ~start ~div:1 4);
  program dma ~addr:src ~n:2 ();
  reg8 g ~now:(slot ~start ~div:1 4) r_dma 0x01;
  go card (slot ~start ~div:1 4 + 1_000);
  check "a second transfer follows the first" (G.dram_byte g 0x10004 = byte 0 && G.dram_byte g 0x10005 = byte 1);
  (* inverting the top bit *)
  let ((g, _) as card) = upload ~control:0x81 ~n:4 ~start () in
  go card (slot ~start ~div:1 4);
  check "8-bit data: every byte inverted"
    (List.for_all (fun i -> G.dram_byte g (0x10000 + i) = byte i lxor 0x80) [ 0; 1; 2; 3 ]);
  let ((g, _) as card) = upload ~control:0xC1 ~n:4 ~start () in
  go card (slot ~start ~div:1 4);
  check "16-bit data: the odd bytes inverted"
    (List.for_all
       (fun i -> G.dram_byte g (0x10000 + i) = if i land 1 = 1 then byte i lxor 0x80 else byte i)
       [ 0; 1; 2; 3 ]);
  (* the rate divisor *)
  let ((g, _) as card) = upload ~control:0x11 ~n:4 ~start () in
  check_int "divisor 3: the first slot" (G.due_at g ~hz) (slot ~start ~div:3 1);
  go card (slot ~start ~div:3 3);
  check_int "divisor 3: the fourth slot next" (G.due_at g ~hz) (slot ~start ~div:3 4);
  (* a masked channel: the slots pass, nothing moves *)
  let ((g, dma) as card) = upload ~unmask:false ~n:4 ~start () in
  go card (slot ~start ~div:1 10);
  check_int "masked: nothing" (G.dram_byte g 0x10000) 0;
  ignore (Dos_dma.port_out dma 0x0A 0x03);
  go card (slot ~start ~div:1 12);
  check "unmasked: the next slots move bytes" (G.dram_byte g 0x10000 = byte 0 && G.dram_byte g 0x10001 = byte 1);
  check_int "and no more yet" (G.dram_byte g 0x10002) 0;
  (* from the card: the count runs out, no byte lands *)
  let ((g, _) as card) = upload ~control:0x23 ~mode:0x44 ~n:4 ~start () in
  go card (slot ~start ~div:1 4);
  check "from the card: DRAM untouched" (List.for_all (fun i -> G.dram_byte g (0x10000 + i) = 0) [ 0; 1; 2; 3 ]);
  check_int "from the card: the flag" (read8 g r_dma) 0x63;
  let ((g, _) as card) = upload ~control:0x03 ~n:4 ~start () in
  go card (slot ~start ~div:1 4);
  check "from the card, the channel reading memory: still no byte lands"
    (List.for_all (fun i -> G.dram_byte g (0x10000 + i) = 0) [ 0; 1; 2; 3 ]);
  (* 41h with bit 0 clear stops *)
  let ((g, _) as card) = upload ~n:4 ~start () in
  reg8 g ~now:start r_dma 0x20;
  go card (slot ~start ~div:1 10);
  check_int "stopped: nothing" (G.dram_byte g 0x10000) 0;
  check_int "stopped: no event" (G.due_at g ~hz) max_int

(* ---------- snapshot ---------- *)

let bytes_of g =
  let w = C.writer () in
  G.write_state w g;
  C.contents w

let read s = G.read_state (C.reader s)
let invalid s = match read s with _ -> false | exception C.Invalid _ -> true

let set_u8 s i v = let b = Bytes.of_string s in Bytes.set_uint8 b i v; Bytes.to_string b
let set_int s i v = let b = Bytes.of_string s in Bytes.set_int64_be b i (Int64.of_int v); Bytes.to_string b

(* offsets in the record *)
let at_status = 1
let at_voice = 3
let at_timer1_length = 60
let at_reset = 99
let at_active = 100
(* the frame grid, 8Fh's voice, then 32 voice records of 48 bytes *)
let at_frame_start = 101
let at_frames = at_frame_start + 8
let at_irq_voice = at_frames + 8
let voice_record = 48
let at_voice_records = at_irq_voice + 1
let at_dram = at_voice_records + (32 * voice_record)

let test_state () =
  let mem = Bytes.init 0x100000 (fun i -> Char.chr (i land 0xFF)) in
  let g = ready () in
  let dma = Dos_dma.create () in
  program dma ~addr:0x2000 ~n:50_000 ();
  poke g 0xABCDE 0x5C;
  out g G.voice_port 9;
  reg8 g r_count1 0x10;
  reg8 g r_count2 0xC0;
  reg8 g r_timers 0x0C;
  out g G.timer_control_port 0x04;
  out g ~now:300 G.timer_data_port 0x23;
  reg16 g r_dma_address 0x2000;
  reg8 g ~now:400 r_dma 0x29;
  G.advance g ~hz ~now:150_000 ~dma ~mem;
  check "saved mid-transfer, after both timers expired"
    (G.dram_byte g 0x20000 = 0 && G.dram_byte g 0x20001 = 1 && G.due_at g ~hz < max_int
     && inp g G.timer_control_port = 0xC0);
  let s = bytes_of g in
  let r = read s in
  check "saved again: the same bytes" (bytes_of r = s);
  check_int "the same next event" (G.due_at r ~hz) (G.due_at g ~hz);
  let dma2 = Dos_dma.create () in
  let w = C.writer () in
  Dos_dma.write_state w dma;
  Dos_dma.read_state (C.reader (C.contents w)) dma2;
  G.advance g ~hz ~now:900_000 ~dma ~mem;
  G.advance r ~hz ~now:900_000 ~dma:dma2 ~mem;
  check "restored: the same card after" (bytes_of r = bytes_of g);
  check_int "the DRAM came along" (G.dram_byte r 0xABCDE) 0x5C;
  check "voice 32 is refused" (invalid (set_u8 s at_voice 32));
  check "a zero-tick period is refused" (invalid (set_int s at_timer1_length 0));
  check "a 257-tick period is refused" (invalid (set_int s at_timer1_length 257));
  check "4Ch bit 3 is refused" (invalid (set_u8 s at_reset 0x08));
  check "13 voices are refused" (invalid (set_u8 s at_active 13));
  check "33 voices are refused" (invalid (set_u8 s at_active 33));
  check "a short DRAM is refused" (invalid (set_int s at_dram (G.dram_bytes - 1)));
  check "a voice IRQ bit in 2X6 is refused" (invalid (set_u8 s at_status 0x20));
  check "a timer and DMA 2X6 is read" (not (invalid (set_u8 s at_status 0x8C)));
  check_int "the DRAM's length where the offsets say" (Int64.to_int (String.get_int64_be s at_dram)) G.dram_bytes;
  (* in time *)
  let g = ready () in
  out g G.timer_control_port 0x04;
  out g ~now:1_000 G.timer_data_port 0x01;
  check "a timer started after the cycle" (not (G.in_time g ~hz ~cycle:999));
  check "started at the cycle" (G.in_time g ~hz ~cycle:1_000);
  advance g (expiry ~start:1_000 ~us:80 256);
  check "expired after the cycle" (not (G.in_time g ~hz ~cycle:(expiry ~start:1_000 ~us:80 256 - 1)));
  let g = ready () in
  let dma = Dos_dma.create () in
  program dma ~addr:0 ~n:10 ();
  reg8 g ~now:50 r_dma 0x01;
  G.advance g ~hz ~now:(slot ~start:50 ~div:1 3) ~dma ~mem;
  check "DMA slots past the cycle" (not (G.in_time g ~hz ~cycle:(slot ~start:50 ~div:1 3 - 1)));
  check "DMA slots up to the cycle" (G.in_time g ~hz ~cycle:(slot ~start:50 ~div:1 3));
  (* crafted counts far past any cycle: refused, not wrapped into the past *)
  let s = bytes_of g in
  let at_dma_slots = 33 and at_timer1_start = 44 and at_timer1_running = 43 and at_timer1_ticks = 52 in
  let far = 1 lsl 61 in
  check "2^61 DMA slots are not in time" (not (G.in_time (read (set_int s at_dma_slots far)) ~hz ~cycle:0));
  let running = set_u8 s at_timer1_running 1 in
  check "a timer starting at max_int is not in time"
    (not (G.in_time (read (set_int running at_timer1_start (max_int - 1_000))) ~hz ~cycle:0));
  (* 2^56 ticks of 80us at 4.77 MHz: a count whose cycle wraps negative *)
  check "2^56 timer ticks are not in time"
    (not (G.in_time (read (set_int (set_int running at_timer1_start 0) at_timer1_ticks (1 lsl 56))) ~hz
            ~cycle:1_000_000_000))

(* One advance to a far cycle and many small ones end on the same card. *)
let test_pull_grain () =
  let mem = Bytes.init 0x100000 (fun i -> Char.chr ((i * 13) land 0xFF)) in
  let make () =
    let g = ready () in
    let dma = Dos_dma.create () in
    program dma ~addr:0x30000 ~n:40_000 ();
    reg8 g r_count1 0x37;
    reg8 g r_count2 0xA0;
    reg8 g r_timers 0x0C;
    out g G.timer_control_port 0x04;
    out g ~now:11 G.timer_data_port 0x03;
    reg16 g r_dma_address 0x0800;
    reg8 g ~now:29 r_dma 0x39;
    (g, dma)
  in
  let until = 2_000_000 in
  let once, d1 = make () in
  G.advance once ~hz ~now:until ~dma:d1 ~mem;
  let often, d2 = make () in
  let st = Random.State.make [| 6 |] in
  let c = ref 0 in
  while !c < until do
    c := min until (!c + 1 + Random.State.int st 5_000);
    G.advance often ~hz ~now:!c ~dma:d2 ~mem
  done;
  check "one advance and many: the same card" (bytes_of once = bytes_of often)

let () =
  test_power_on ();
  test_probe ();
  test_reset ();
  test_timers ();
  test_irq_gates ();
  test_dma ();
  test_state ();
  test_pull_grain ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_string "dos gus: all passed\n"
