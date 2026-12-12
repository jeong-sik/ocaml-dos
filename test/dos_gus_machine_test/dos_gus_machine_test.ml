(* RFC 0008 stage 6c: the GUS in the machine (the card on its own:
   test/dos_gus_test and test/dos_gus_voice_test). Ports 240h-24Fh and
   340h-347h reach a plugged card; its line asks IRQ 5 on its rise and
   withdraws an untaken ask on its fall; a guest's handler takes each
   timer expiry; the listener's copy sounds the voices from the card's
   DRAM; a DMA unit under a voice sounds from its slot, also when a DSP
   change later in the same step comes first in the step's order; sound
   turned on late gives the samples it would have given from the start,
   however often they are taken, and sound on or off leaves the card and
   the machine alike. *)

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

let cpu_hz = Dos_ports.speed_hz Dos_ports.pc_speed
let rate = Dos_audio.opl2_rate

(* GF1 registers and bits *)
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
let r_dma = 0x41
let r_dma_address = 0x42
let r_dram_low = 0x43
let r_dram_high = 0x44
let r_timer_control = 0x45
let r_timer1 = 0x46
let r_reset = 0x4C
let running = 0x07
let dacs_off = 0x05
let stopped = 0x01
let loop = 0x08
let both_ways = 0x18
let full = 0xFFF0
let one = 0x0400
let center = 7
let sample = 512
let timer_command = 0x04
let start_timer1 = 0x01
let clear_timers = 0x80
let timer1_irq = 0x04
let dram_shift = 4
let unanswered = 0xFF

let ports m = m.Dos_state.ports
let out m p v = Dos_ports.port_out (ports m) p v
let inp m p = Dos_ports.port_in (ports m) p

let reg16 m r v =
  out m G.select_port r;
  out m G.data_low_port (v land 0xFF);
  out m G.data_high_port (v lsr 8)

let reg8 m r v =
  out m G.select_port r;
  out m G.data_high_port v

let voice m v = out m G.voice_port v

let poke m a v =
  reg16 m r_dram_low (a land 0xFFFF);
  reg8 m r_dram_high (a lsr 16);
  out m G.dram_port v

let gus_machine ?sound_blaster () =
  let m = Dos_machine.create ?sound_blaster () in
  Dos_ports.plug_gus (ports m) (Some (G.create ()));
  m

let card m = match Dos_ports.gus (ports m) with Some g -> g | None -> failwith "no GUS"

let card_bytes m =
  let w = Dos_snap_codec.writer () in
  G.write_state w (card m);
  Dos_snap_codec.contents w

(* The machine at [cycle]: the CPU's count and the port side's time
   together, as a step leaves them. *)
let advance m cycle =
  let cpu = Dos_machine.cpu_of m in
  Cpu86.load_state cpu { (Cpu86.save_state cpu) with Cpu86.saved_cycles = cycle };
  Dos_ports.set_now (ports m) cycle

let samples b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))

let take m ~cycle =
  match Dos_ports.take_audio (ports m) ~cycle with
  | Some b -> samples b
  | None -> [||]

let frame_hz_base = 617_400
let up c ~num ~den = ((c * num) + den - 1) / den

(* the cycle of frame [k] of 14 voices out of reset at 0 *)
let frame_cycle k = up k ~num:(14 * cpu_hz) ~den:frame_hz_base

let read16 m r =
  out m G.select_port r;
  let low = inp m G.data_low_port in
  low lor (inp m G.data_high_port lsl 8)

let read_offset = 0x80

let position m v =
  voice m v;
  ((read16 m (read_offset + r_position_high) lsl 16) lor read16 m (read_offset + r_position_low)) / sample

(* voice [v] held at DRAM byte [at], full volume, in the middle *)
let park m v ~at =
  voice m v;
  reg16 m r_position_high ((at * sample) lsr 16);
  reg16 m r_position_low ((at * sample) land 0xFFFF);
  reg16 m r_volume full;
  reg8 m r_pan center;
  reg8 m r_volume_control stopped;
  reg8 m r_wave stopped

(* voice [v] looping over DRAM [from, until) *)
let play m v ~from ~until ~f ~vol ~pan ~control =
  voice m v;
  reg16 m r_start_high ((from * sample) lsr 16);
  reg16 m r_start_low ((from * sample) land 0xFFFF);
  reg16 m r_end_high ((until * sample) lsr 16);
  reg16 m r_end_low ((until * sample) land 0xFFFF);
  reg16 m r_position_high ((from * sample) lsr 16);
  reg16 m r_position_low ((from * sample) land 0xFFFF);
  reg16 m r_frequency f;
  reg16 m r_volume vol;
  reg8 m r_pan pan;
  reg8 m r_volume_control stopped;
  reg8 m r_wave control

(* channel [ch]'s registers on the first DMA controller: address, page,
   count, mode, mask *)
let dma_ports = [| (0x00, 0x87, 0x01); (0x02, 0x83, 0x03); (0x04, 0x81, 0x05); (0x06, 0x82, 0x07) |]

let program_dma m ~ch ~addr ~n =
  let a, page, count = dma_ports.(ch) in
  List.iter
    (fun (p, v) -> out m p v)
    [ (0x0A, 0x04 lor ch); (0x0C, 0); (0x0B, 0x48 lor ch); (a, addr land 0xFF); (a, (addr lsr 8) land 0xFF);
      (page, addr lsr 16); (count, (n - 1) land 0xFF); (count, (n - 1) lsr 8); (0x0A, ch) ]

(* the GF1's DMA upload of [n] bytes at [addr] to DRAM [dram], one byte
   every [divisor] / 650 kHz *)
let upload m ~addr ~n ~dram ~divisor =
  program_dma m ~ch:3 ~addr ~n;
  reg16 m r_dma_address (dram lsr dram_shift);
  reg8 m r_dma (0x01 lor ((divisor - 1) lsl 3))

(* one voice's level, each side, for a signed byte [b] at full volume in
   the middle (pan 7: 46341 / 65536, Dos_gus_voice), as the machine
   scales it *)
let pan_middle_q16 = 46341
let q16_shift = 16
let middle b = Dos_audio.sb_level (((b lsl 8) * pan_middle_q16) asr q16_shift)

let timer1_every_tick m =
  reg8 m r_reset running;
  reg8 m r_timer_control timer1_irq;
  reg8 m r_timer1 0xFF;
  out m G.timer_control_port timer_command;
  out m G.timer_data_port start_timer1

let clear_timer_irq m =
  out m G.timer_control_port timer_command;
  out m G.timer_data_port clear_timers

(* ---------- ports ---------- *)

let test_ports () =
  let plain = Dos_machine.create () in
  List.iter
    (fun p -> check_int (Printf.sprintf "no GUS: %Xh reads FFh" p) (Dos_ports.port_in (ports plain) p) unanswered)
    [ G.irq_status_port; G.select_port; G.data_high_port; G.dram_port ];
  let m = gus_machine () in
  check_int "2X6 at power-on" (inp m G.irq_status_port) 0;
  check_int "2X8 at power-on" (inp m G.timer_control_port) 0;
  out m G.select_port 0x4C;
  check_int "3X3 reads the register" (inp m G.select_port) 0x4C;
  List.iter
    (fun p -> check_int (Printf.sprintf "%Xh: the card does not answer" p) (inp m p) unanswered)
    [ 0x24A; 0x24F; 0x340; 0x341; 0x346; 0x348 ];
  poke m 0x12345 0x5A;
  check_int "3X7 reads back the poked byte" (inp m G.dram_port) 0x5A;
  check_int "the card's DRAM" (G.dram_byte (card m) 0x12345) 0x5A;
  check_int "IRQ 5's vector" (Dos_pic.vector Dos_pic.Gus) 0x0D;
  (* an access sees the card at its own cycle, events and frames run *)
  let m = gus_machine () in
  timer1_every_tick m;
  advance m (G.due_at (card m) ~hz:cpu_hz);
  check_int "2X6 read at the expiry, no step between: timer 1" (inp m G.irq_status_port) timer1_irq;
  let m = gus_machine () in
  reg8 m r_reset running;
  play m 0 ~from:0 ~until:5000 ~f:one ~vol:full ~pan:center ~control:0;
  let c = frame_cycle 1000 in
  advance m c;
  voice m 0;
  reg16 m r_frequency 0;
  advance m (c + 100_000);
  check_int "a write at frame 1000 stops the voice there" (position m 0) 1000;
  let on = Dos_machine.create () in
  Dos_ports.start_audio (ports on) ~rate ~cycle:0;
  check "no plugging once sound is on"
    (match Dos_ports.plug_gus (ports on) (Some (G.create ())) with
     | () -> false
     | exception Invalid_argument _ -> true)

(* ---------- the IRQ line ---------- *)

let test_plugged_high () =
  let g = G.create () in
  let w p v = ignore (G.port_out g ~now:0 p v) in
  let r8 r v = w G.select_port r; w G.data_high_port v in
  r8 r_reset running;
  r8 r_timer_control timer1_irq;
  r8 r_timer1 0xFF;
  w G.timer_control_port timer_command;
  w G.timer_data_port start_timer1;
  G.advance g ~hz:cpu_hz ~now:(G.due_at g ~hz:cpu_hz) ~dma:(Dos_dma.create ()) ~mem:(Bytes.create 16);
  check "a card with its line high" (G.irq_line g);
  let m = Dos_machine.create () in
  Dos_ports.plug_gus (ports m) (Some g);
  ignore (inp m G.irq_status_port);
  check "plugged high: no new edge, no ask" (not (Dos_pic.requested (Dos_ports.pic (ports m)) Dos_pic.Gus))

let test_line () =
  let m = gus_machine () in
  let p = ports m and pic = Dos_ports.pic (ports m) in
  timer1_every_tick m;
  let due () = G.due_at (card m) ~hz:cpu_hz in
  let step_at c =
    advance m c;
    Dos_ports.run_gus p ~cycle:c
  in
  let first = due () in
  step_at (first - 1);
  check "a cycle before the expiry: no ask" (not (Dos_pic.requested pic Dos_pic.Gus));
  step_at first;
  check "the expiry: IRQ 5 asked" (Dos_pic.requested pic Dos_pic.Gus);
  Dos_pic.acknowledge pic Dos_pic.Gus;
  step_at (due ());
  check "the line still high: no new ask" (not (Dos_pic.requested pic Dos_pic.Gus));
  clear_timer_irq m;
  step_at (due ());
  check "low, then high again: asked" (Dos_pic.requested pic Dos_pic.Gus);
  clear_timer_irq m;
  check "the line falls before the CPU took it: the ask goes" (not (Dos_pic.requested pic Dos_pic.Gus));
  step_at (due ());
  check "asked again" (Dos_pic.requested pic Dos_pic.Gus);
  reg8 m r_reset 0x03;
  check "4Ch bit 2 off drops the line and the ask" (not (Dos_pic.requested pic Dos_pic.Gus));
  (* no event due: a step does not pull the card *)
  let m = gus_machine () in
  Dos_machine.load_com m "\xEB\xFE";
  advance m 0;
  reg8 m r_reset running;
  play m 0 ~from:0 ~until:5000 ~f:one ~vol:full ~pan:center ~control:loop;
  let before = card_bytes m in
  advance m 50_000;
  ignore (Dos_machine.step m);
  check "no event due: the step leaves the card as it was" (card_bytes m = before)

(* A guest's IRQ 5 handler counts and clears each timer 1 expiry. The
   program: sti; jmp $. The handler at 110h: push ax; push dx; inc byte
   cs:[180h]; 2X8 <- 04h; 2X9 <- 80h; EOI; pop dx; pop ax; iret. *)
let handler_at = 0x110
let count_at = 0x180

let guest =
  let code = "\xFB\xEB\xFE" in
  let handler =
    "\x50\x52\x2E\xFE\x06\x80\x01\xBA\x48\x02\xB0\x04\xEE\x42\xB0\x80\xEE\xB0\x20\xE6\x20\x5A\x58\xCF"
  in
  code ^ String.make (handler_at - 0x100 - String.length code) '\x90' ^ handler

let test_guest_irq () =
  let m = gus_machine () in
  Dos_machine.load_com m guest;
  let cpu = Dos_machine.cpu_of m in
  let cs = Cpu86.seg cpu 1 in
  let vector = Dos_pic.vector Dos_pic.Gus * 4 in
  Bytes.set_uint16_le m.Dos_state.mem vector handler_at;
  Bytes.set_uint16_le m.Dos_state.mem (vector + 2) cs;
  Dos_ports.set_now (ports m) (Cpu86.cycles cpu);
  reg8 m r_reset running;
  reg8 m r_timer_control timer1_irq;
  reg8 m r_timer1 0x00;
  out m G.timer_control_port timer_command;
  out m G.timer_data_port start_timer1;
  let first = G.due_at (card m) ~hz:cpu_hz in
  let period = 256 * 80 * cpu_hz / 1_000_000 in
  let until = first + (4 * period) + (period / 2) in
  while Cpu86.cycles cpu < until do
    ignore (Dos_machine.step m)
  done;
  check_int "five expiries, five IRQs taken" (Bytes.get_uint8 m.Dos_state.mem ((cs * 16) + count_at)) 5;
  check "the handler cleared the last one" (not (G.irq_line (card m)))

(* ---------- sound ---------- *)

let test_sound () =
  let m = gus_machine () in
  Dos_ports.start_audio (ports m) ~rate ~cycle:0;
  poke m 100 0x40;
  park m 0 ~at:100;
  check "in reset: silence" (Array.for_all (( = ) 0) (take m ~cycle:10_000));
  advance m 10_000;
  reg8 m r_reset running;
  let s = take m ~cycle:20_000 in
  check "running: the byte under voice 0, both sides"
    (Array.length s > 50 && Array.for_all (( = ) (middle 0x40)) (Array.sub s (Array.length s - 50) 50));
  advance m 20_000;
  reg8 m r_reset dacs_off;
  let s = take m ~cycle:30_000 in
  check "the DACs off: silence" (Array.for_all (( = ) 0) (Array.sub s 1 (Array.length s - 1)));
  advance m 30_000;
  reg8 m r_reset running;
  advance m 31_000;
  poke m 100 0xC0;
  let s = take m ~cycle:40_000 in
  check "a 3X7 write under the voice: heard from its cycle"
    (s.(Array.length s - 1) = middle (-0x40) && Array.exists (( = ) (middle 0x40)) s);
  advance m 40_000;
  reg8 m r_reset 0;
  let s = take m ~cycle:50_000 in
  check "a master reset: silence" (Array.for_all (( = ) 0) (Array.sub s 1 (Array.length s - 1)));
  (* a voice moving over a ramp: the level moves frame by frame *)
  let m = gus_machine () in
  Dos_ports.start_audio (ports m) ~rate ~cycle:0;
  for a = 0 to 199 do poke m (2000 + a) a done;
  reg8 m r_reset running;
  play m 0 ~from:2000 ~until:2199 ~f:one ~vol:full ~pan:center ~control:0;
  let s = take m ~cycle:(frame_cycle 100) in
  let tail = Array.sub s 20 60 in
  check "a moving voice: the samples rise with the ramp"
    (Array.for_all Fun.id (Array.init 59 (fun i -> tail.(i + 1) > tail.(i))));
  (* stereo: pan 0 is all left *)
  let m = gus_machine () in
  Dos_ports.start_audio ~channels:Dos_audio.Stereo (ports m) ~rate ~cycle:0;
  poke m 100 0x40;
  park m 0 ~at:100;
  reg8 m r_pan 0;
  reg8 m r_reset running;
  let s = take m ~cycle:10_000 in
  let n = Array.length s / 2 in
  check "stereo, pan 0: left only"
    (s.(2 * (n - 1)) = Dos_audio.sb_level 0x4000 && s.((2 * (n - 1)) + 1) = 0)

(* A DSP byte at [e] and GUS DMA units under voice 0 at slots [s] near
   it. Stepped once over both, the machine runs the DSP first; stepped
   at each, in cycle order. Either way the samples are the same: a DSP
   change first runs the GUS's events due by then, and a GUS unit's
   sound up to its slot sees the DSP's changes before it. With the DSP
   playing 80h, silence, the GUS's unit is heard from its slot as on a
   machine without the DSP. *)
let dram_at = 0x1000
let gus_source = 0x30000
let sb_source = 0x20000
let sb_bytes = 64
let time_constant = 256 - 100
let sb_at = 10_000
let lead = 370
let after_byte = 40
let units = 4

let silent _ = 0x80
let swinging i = if i land 1 = 0 then 0xC0 else 0x40

let start_dsp m ~bytes =
  Bytes.blit_string (String.init sb_bytes (fun i -> Char.chr (bytes i))) 0 m.Dos_state.mem sb_source sb_bytes;
  program_dma m ~ch:1 ~addr:sb_source ~n:sb_bytes;
  List.iter (out m 0x22C) [ 0xD1; 0x40; time_constant; 0x14; (sb_bytes - 1) land 0xFF; (sb_bytes - 1) lsr 8 ]

let dsp_due m =
  match Dos_ports.sound_blaster (ports m) with
  | Some sb -> Dos_sb.due_at sb
  | None -> max_int

(* the DSP started at [sb_at], stepped at its first byte: the cycles of
   its first and second bytes *)
let dsp_bytes () =
  let m = Dos_machine.create ~sound_blaster:Dos_sb.Sb2 () in
  Dos_machine.load_com m "\xEB\xFE";
  advance m sb_at;
  start_dsp m ~bytes:silent;
  let first = dsp_due m in
  advance m first;
  ignore (Dos_machine.step m);
  (first, dsp_due m)

(* [upload_at]: the cycle the upload starts; [steps s]: where the machine
   steps after it, [s] the first unit's slot; [moving]: voice 1 loops
   meanwhile *)
let order_run ?(moving = false) ~dsp ~sound ~bytes ~upload_at ~steps ~first ~e () =
  let m = gus_machine ?sound_blaster:(if dsp then Some Dos_sb.Sb2 else None) () in
  Dos_machine.load_com m "\xEB\xFE";
  advance m 0;
  if sound then Dos_ports.start_audio (ports m) ~rate ~cycle:0;
  reg8 m r_reset running;
  park m 0 ~at:dram_at;
  if moving then play m 1 ~from:0 ~until:dram_at ~f:one ~vol:full ~pan:center ~control:loop;
  Bytes.fill m.Dos_state.mem gus_source units '\x40';
  advance m sb_at;
  if dsp then start_dsp m ~bytes;
  advance m first;
  ignore (Dos_machine.step m);
  advance m upload_at;
  upload m ~addr:gus_source ~n:units ~dram:dram_at ~divisor:1;
  let s = G.due_at (card m) ~hz:cpu_hz in
  let cpu = Dos_machine.cpu_of m in
  List.iter
    (fun p ->
      advance m (max p (Cpu86.cycles cpu));
      ignore (Dos_machine.step m))
    (steps s);
  (m, s, take m ~cycle:(List.fold_left max (e + after_byte) (steps s)))

let div_round a b = if a >= 0 then (a + (b / 2)) / b else -((-a + (b / 2)) / b)

(* Sound taken while a GUS event is due but not run yet stops short of
   it: the next step runs it at its own cycle. *)
let test_take_stops () =
  let go ~early =
    let m = gus_machine () in
    Dos_ports.start_audio (ports m) ~rate ~cycle:0;
    reg8 m r_reset running;
    park m 0 ~at:dram_at;
    Bytes.fill m.Dos_state.mem gus_source units '\x40';
    advance m 5_000;
    upload m ~addr:gus_source ~n:units ~dram:dram_at ~divisor:4;
    let s = G.due_at (card m) ~hz:cpu_hz in
    advance m (s + 300);
    let before = if early then take m ~cycle:(s + 300) else [||] in
    Dos_ports.run_gus (ports m) ~cycle:(s + 300);
    (before, Array.append before (take m ~cycle:(s + 300)), s)
  in
  let before, early, s = go ~early:true in
  let _, late, _ = go ~early:false in
  check "taken before the event: only up to it" (Array.length before * cpu_hz / rate <= s);
  check "taken before and after the event, or after: the same samples" (early = late)

let test_dsp_order () =
  let first, e = dsp_bytes () in
  check "the DSP's bytes are due" (sb_at <= first && first + lead < e && e < max_int);
  let once _ = [ e + after_byte ] in
  let each s = List.sort compare [ s; e; e + after_byte ] in
  (* units before the DSP's byte *)
  let go ~dsp ~sound ~steps = order_run ~dsp ~sound ~bytes:silent ~upload_at:(e - lead) ~steps ~first ~e () in
  let m, s, with_dsp = go ~dsp:true ~sound:true ~steps:once in
  let _, _, alone = go ~dsp:false ~sound:true ~steps:once in
  let _, _, stepped = go ~dsp:true ~sound:true ~steps:each in
  check "the DSP's byte is in the step" (s < e && dsp_due m > e);
  check "the DSP's silence leaves the GUS's samples" (with_dsp = alone);
  check "one step or one at each event: the same samples" (with_dsp = stepped);
  let span i = (i * cpu_hz / rate, (i + 1) * cpu_hz / rate) in
  let whole lo hi = List.filter (fun i -> let a, b = span i in a > lo && b < hi) (List.init (Array.length with_dsp) Fun.id) in
  let between = whole s e and before = whole 0 s in
  check "samples between the slot and the DSP's byte" (List.length between >= 2 && List.length before >= 2);
  check "the unit heard from its slot" (List.for_all (fun i -> with_dsp.(i) = middle 0x40) between);
  let i = s * rate / cpu_hz in
  let i = if (i + 1) * cpu_hz / rate <= s then i + 1 else i in
  let a, b = span i in
  check_int "the sample holding the slot: silence, then the unit from the slot's cycle" with_dsp.(i)
    (div_round (2 * middle 0x40 * (b - s)) (2 * (b - a)));
  check "and not before" (List.for_all (fun i -> with_dsp.(i) = 0) before);
  let off, _, _ = go ~dsp:true ~sound:false ~steps:once in
  check "sound on or off: the same card" (card_bytes m = card_bytes off);
  check "sound on or off: the same machine" (Dos_snapshot.save m = Dos_snapshot.save off);
  (* units just after a DSP byte that changes the level *)
  let go ~steps = order_run ~dsp:true ~sound:true ~bytes:swinging ~upload_at:(e - 4) ~steps ~first ~e () in
  let _, s, once_after = go ~steps:once in
  let _, _, each_after = go ~steps:each in
  check "the units come after the DSP's byte" (s > e && s < e + after_byte);
  check "after a DSP change: one step or one at each event, the same samples" (once_after = each_after);
  (* A voice moving through the step, the step at each cycle of two
     frames after the DSP's byte. With sound on the DSP's byte pulls the
     card to [e] first; the step still pulls it to its own cycle, as with
     sound off. *)
  let card_at ~steps ~sound =
    let m, _, _ =
      order_run ~moving:true ~dsp:true ~sound ~bytes:silent ~upload_at:(e - lead) ~steps:(fun _ -> steps)
        ~first ~e ()
    in
    card_bytes m
  in
  let differ steps =
    List.length
      (List.filter
         (fun d -> card_at ~steps:(steps d) ~sound:true <> card_at ~steps:(steps d) ~sound:false)
         (List.init (2 * frame_cycle 1) (fun i -> i + 1)))
  in
  check_int "a moving voice, the step anywhere in two frames after the DSP's byte: sound on or off, the same card"
    (differ (fun d -> [ e + d ])) 0;
  (* the units already run by a step before the byte: nothing of the
     GUS's is due at it, and the DSP's byte leaves the card alone *)
  check_int "nothing due at the DSP's byte: sound on or off, the same card"
    (differ (fun d -> [ e - after_byte; e + d ])) 0

(* Voices looping both ways over bytes a DMA upload brings, register
   writes along the way, the machine stepped in random strides. *)
let k =
  let rec gcd a b = if b = 0 then a else gcd b (a mod b) in
  rate / gcd cpu_hz rate

let late = k * cpu_hz / rate
let until = (2 * late) + 23_456

let source_bytes = 4000

let writes =
  [ (5_000, fun m -> upload m ~addr:gus_source ~n:source_bytes ~dram:0 ~divisor:3);
    (400_000, fun m -> voice m 0; reg16 m r_volume 0xC000);
    (late - 3_000, fun m -> reg8 m r_reset dacs_off);
    (late + 40_000, fun m -> reg8 m r_reset running);
    (late + 90_000, fun m -> reg8 m r_voices (20 - 1));
    (late + 200_000, fun m -> poke m 1500 0x7F; poke m 1501 0x81);
    (late + 500_000, fun m -> play m 1 ~from:3000 ~until:3999 ~f:0x1234 ~vol:0xE000 ~pan:15 ~control:loop) ]

(* the cycles every run steps at: random strides, each write's cycle and
   the late start's *)
let points =
  let st = Random.State.make [| 6; 12 |] in
  let rec go c acc = if c >= until then acc else go (c + 1 + Random.State.int st 2_000) (c :: acc) in
  List.sort_uniq compare (until :: late :: List.map fst writes @ go 0 [])

(* [start]: where sound starts, if at all; [every]: take the samples after
   every that many steps, or only at the end for 0 *)
let drive ~start ~every =
  let m = gus_machine () in
  Dos_machine.load_com m "\xEB\xFE";
  advance m 0;
  Bytes.blit_string (String.init source_bytes (fun i -> Char.chr (((i * 37) + 11) land 0xFF))) 0
    m.Dos_state.mem gus_source source_bytes;
  if start = Some 0 then Dos_ports.start_audio (ports m) ~rate ~cycle:0;
  reg8 m r_reset running;
  play m 0 ~from:0 ~until:2000 ~f:one ~vol:full ~pan:3 ~control:loop;
  play m 2 ~from:200 ~until:800 ~f:0x0733 ~vol:0xD000 ~pan:12 ~control:both_ways;
  let taken = Buffer.create 65536 in
  let keep a = Array.iter (fun v -> Buffer.add_int16_le taken v) a in
  let cpu = Dos_machine.cpu_of m in
  List.iteri
    (fun i p ->
      advance m (max p (Cpu86.cycles cpu));
      if start = Some p && p > 0 then Dos_ports.start_audio (ports m) ~rate ~cycle:p;
      List.iter (fun (at, w) -> if at = p then w m) writes;
      ignore (Dos_machine.step m);
      if every > 0 && (i + 1) mod every = 0 then keep (take m ~cycle:(Cpu86.cycles cpu)))
    points;
  if start <> None then keep (take m ~cycle:until);
  (m, samples (Buffer.to_bytes taken))

(* 0Eh written while sound is on: the copy plays at the new rate from
   the write, as a copy taken after the write does *)
let test_active_retake () =
  let go ~start =
    let m = gus_machine () in
    advance m 0;
    if start = 0 then Dos_ports.start_audio (ports m) ~rate ~cycle:0;
    for a = 0 to 127 do poke m (2000 + a) a done;
    reg8 m r_reset running;
    play m 0 ~from:2000 ~until:2127 ~f:one ~vol:full ~pan:center ~control:loop;
    advance m (late - 10_000);
    reg8 m r_voices (28 - 1);
    advance m late;
    if start = late then Dos_ports.start_audio (ports m) ~rate ~cycle:late;
    take m ~cycle:(late + 50_000)
  in
  let from_0 = go ~start:0 and from_late = go ~start:late in
  check "0Eh with sound on: the copy at the new rate, as one taken after"
    (Array.length from_0 > k && Array.sub from_0 k (Array.length from_0 - k) = from_late)

let test_late_start () =
  let m0, often = drive ~start:(Some 0) ~every:1 in
  let _, seldom = drive ~start:(Some 0) ~every:0 in
  let ml, from_late = drive ~start:(Some late) ~every:7 in
  let off, _ = drive ~start:None ~every:0 in
  check "the voices sound" (List.length (List.sort_uniq compare (Array.to_list often)) > 50);
  check "taken every step or once: the same samples" (often = seldom);
  check_int "samples from the late start" (Array.length from_late) (Array.length often - k);
  check "turned on late, the samples a start at 0 gives from there"
    (from_late = Array.sub often k (Array.length often - k));
  check "sound on or off: the same card" (card_bytes m0 = card_bytes off && card_bytes ml = card_bytes off);
  check "sound on or off: the same machine" (Dos_snapshot.save m0 = Dos_snapshot.save off)

let () =
  test_ports ();
  test_line ();
  test_plugged_high ();
  test_guest_irq ();
  test_sound ();
  test_take_stops ();
  test_dsp_order ();
  test_active_retake ();
  test_late_start ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_string "dos gus machine: all passed\n"
