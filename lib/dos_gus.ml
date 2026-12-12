module C = Dos_snap_codec

let base_port = 0x240
let mix_port = base_port
let irq_status_port = base_port + 0x6
let timer_control_port = base_port + 0x8
let timer_data_port = base_port + 0x9
let synth_port = base_port + 0x100
let voice_port = synth_port + 0x2
let select_port = synth_port + 0x3
let data_low_port = synth_port + 0x4
let data_high_port = synth_port + 0x5
let dram_port = synth_port + 0x7

let dram_bytes = 1 lsl 20
let dram_mask = dram_bytes - 1
let byte_mask = 0xFF
let word_mask = 0xFFFF
let byte_bits = 8
let unreadable = word_mask

(* 2X0: bit 3 enables the IRQ and DMA latches; the model gates only the
   IRQ line with it, the DMA runs without. The board comes up with 0Bh
   (DOSBox-staging), the latches on as ULTRINIT leaves them. *)
let latches_bit = 0x08
let power_on_mix = 0x0B

(* 2X6; bits 5 and 6 are the voices' flags, read from them *)
let timer1_irq = 0x04
let timer2_irq = 0x08
let wave_irq = 0x20
let volume_irq = 0x40
let dma_irq = 0x80
let status_bits = timer1_irq lor timer2_irq lor dma_irq

(* 2X8 reads; 2X9 writes, taken while the 2X8 latch holds 04h *)
let timer1_expired = 0x40
let timer2_expired = 0x20
let any_expired = 0x80
let timer_command = 0x04
let start1_bit = 0x01
let start2_bit = 0x02
let mask2_bit = 0x20
let mask1_bit = 0x40
let clear_bit = 0x80

(* 3X2: 32 voices *)
let voice_mask = 0x1F

(* 8Fh: the voice in bits 4-0, bit 5 always set, bits 6 and 7 clear for a
   volume and a wave flag *)
let source_always = 0x20
let source_no_volume = 0x40
let source_no_wave = 0x80

(* the registers 3X3 selects: the voices' 00h-0Dh, read at 80h-8Dh; 0Eh,
   read at 8Eh; 8Fh, read only; the globals read and write at one number *)
let reg_active_voices = 0x0E
let reg_read_offset = 0x80
let reg_irq_source = 0x8F
let reg_dma_control = 0x41
let reg_dma_address = 0x42
let reg_dram_low = 0x43
let reg_dram_high = 0x44
let reg_timer_control = 0x45
let reg_timer1_count = 0x46
let reg_timer2_count = 0x47
let reg_sampling = 0x49
let reg_reset = 0x4C

(* 41h *)
let dma_enable = 0x01
let dma_from_card = 0x02
let dma_rate_shift = 3
let dma_rate_mask = 0x03
let dma_tc_irq = 0x20
let dma_data16 = 0x40 (* on writes; on reads the terminal count flag *)
let dma_tc_flag = 0x40
let dma_invert = 0x80
let invert_bit = 0x80
let dma_max_hz = 650_000
let dma_address_shift = 4
let dram_high_shift = 16
let dram_high_mask = 0x0F

(* 45h *)
let timer1_irq_enable = 0x04
let timer2_irq_enable = 0x08

(* 49h: bit 6 is the recording DMA's flag, which never sets *)
let sampling_flag = 0x40

(* 4Ch: bit 0 runs the GF1 (0 holds it in reset), bit 1 the DACs, bit 2
   its IRQs; the rest reserved *)
let reset_run = 0x01
let reset_dac = 0x02
let reset_irq_enable = 0x04
let reset_sound = reset_run lor reset_dac
let reset_mask = 0x07

(* 0Eh: bits 5-0 are the voices less one, 14 to 32; the read sets bits
   7-6 *)
let min_voices = 14
let max_voices = 32
let voices_field = 0x3F
let voices_read_bits = 0xC0

(* The GF1 runs every active voice once a frame, 617400 / n frames a
   second for n voices (the SDK's 1,000,000 / (1.619695497 n)): 44.1kHz
   with 14. *)
let frame_hz_base = 617_400

let timer_ticks = 0x100
let timer1_us = 80
let timer2_us = 320
let us_per_second = 1_000_000

type timer = {
  us : int;                      (* the tick *)
  mutable count : int;           (* 46h or 47h *)
  mutable running : bool;
  mutable start : int;           (* the cycle it started *)
  mutable before : int;          (* ticks from [start] to this period *)
  mutable length : int;          (* ticks in this period, 1-256 *)
  mutable masked : bool;
  mutable expired : bool;
}

type t = {
  dram : Bytes.t;
  mutable mix : int;
  mutable status : int;
  mutable command : int;         (* the 2X8 latch *)
  mutable voice : int;
  mutable select : int;
  mutable low : int;             (* the 3X4 latch *)
  mutable dram_address : int;
  mutable dma_control : int;     (* 41h as written *)
  mutable dma_flag : bool;
  mutable dma_position : int;
  mutable dma_running : bool;
  mutable dma_start : int;
  mutable dma_slots : int;
  mutable timer_control : int;
  timer1 : timer;
  timer2 : timer;
  mutable sampling : int;
  mutable reset : int;
  mutable active : int;          (* 0Eh: the voices that run *)
  voices : Dos_gus_voice.t array;
  mutable frame_start : int;     (* the cycle the frame grid starts *)
  mutable frames : int;          (* frames run since *)
  mutable irq_voice : int;       (* where 8Fh looks first *)
  (* From the voices, renewed whenever a flag may rise or fall: the 2X6
     voice bits and the frame at which an active voice next raises a flag
     (max_int for none). Not in the record. *)
  mutable voice_status : int;
  mutable voice_due : int;
  (* run just before a DRAM byte changes, with its cycle: the listener's
     hook ({!on_dram_write}), not machine state *)
  mutable on_dram : int -> unit;
}

let new_timer us =
  { us; count = 0; running = false; start = 0; before = 0; length = timer_ticks; masked = false;
    expired = false }

let create () =
  { dram = Bytes.make dram_bytes '\000'; mix = power_on_mix; status = 0; command = 0; voice = 0; select = 0;
    low = 0; dram_address = 0; dma_control = 0; dma_flag = false; dma_position = 0;
    dma_running = false; dma_start = 0; dma_slots = 0; timer_control = 0;
    timer1 = new_timer timer1_us; timer2 = new_timer timer2_us; sampling = 0; reset = 0;
    active = min_voices; voices = Array.init max_voices (fun _ -> Dos_gus_voice.create ());
    frame_start = 0; frames = 0; irq_voice = 0; voice_status = 0; voice_due = max_int;
    on_dram = ignore }

(* [c * num / den] rounded up and down, for any [c] whose
   [(c mod den) * num] fits *)
let mul_div_up c ~num ~den = (c / den * num) + (((c mod den * num) + den - 1) / den)
let mul_div c ~num ~den = (c / den * num) + (c mod den * num / den)

let tick_cycle ~hz tm k = tm.start + mul_div_up k ~num:(tm.us * hz) ~den:us_per_second
let expiry ~hz tm = tick_cycle ~hz tm (tm.before + tm.length)

let dma_divisor t = ((t.dma_control lsr dma_rate_shift) land dma_rate_mask) + 1
let slot_cycle ~hz t k = t.dma_start + mul_div_up k ~num:(dma_divisor t * hz) ~den:dma_max_hz

let running t = t.reset land reset_run <> 0
let frame_cycle ~hz t k = t.frame_start + mul_div_up k ~num:(t.active * hz) ~den:frame_hz_base

(* ---------- voices ---------- *)

let refresh_voices t =
  let status = ref 0 and due = ref max_int in
  for i = 0 to t.active - 1 do
    let v = t.voices.(i) in
    if Dos_gus_voice.wave_irq v then status := !status lor wave_irq;
    if Dos_gus_voice.volume_irq v then status := !status lor volume_irq;
    match Dos_gus_voice.frames_to_irq v with
    | Some f when running t -> due := min !due (t.frames + f)
    | Some _ | None -> ()
  done;
  t.voice_status <- !status;
  t.voice_due <- !due

let start_frames t ~now =
  t.frame_start <- now;
  t.frames <- 0

(* 8Fh: the first active voice with a flag from [irq_voice] on, round the
   active ones; [clear], for a 3X5 read, takes that voice's flags down
   and moves [irq_voice] on to the next flagged voice after it, if any
   (DOSBox-staging's pointer moves on when a read clears its voice; the
   SDK: "this register will behave like a fifo"). With no flag up it
   names [irq_voice] with both bits clear of a flag. *)
let irq_source t ~clear =
  let flagged i = Dos_gus_voice.wave_irq t.voices.(i) || Dos_gus_voice.volume_irq t.voices.(i) in
  let find ~from =
    let from = if from < t.active then from else 0 in
    let rec go k = if k = t.active then None else
        let i = (from + k) mod t.active in
        if flagged i then Some i else go (k + 1)
    in
    go 0
  in
  match find ~from:t.irq_voice with
  | None -> t.irq_voice lor source_always lor source_no_volume lor source_no_wave
  | Some i ->
    let v = t.voices.(i) in
    let value =
      i lor source_always
      lor (if Dos_gus_voice.volume_irq v then 0 else source_no_volume)
      lor (if Dos_gus_voice.wave_irq v then 0 else source_no_wave)
    in
    if clear then begin
      Dos_gus_voice.clear_irqs v;
      t.irq_voice <- Option.value (find ~from:(i + 1)) ~default:i;
      refresh_voices t
    end;
    value

(* ---------- IRQ ---------- *)

let irq_status t = t.status lor t.voice_status

let irq_line t =
  irq_status t <> 0 && t.mix land latches_bit <> 0 && t.reset land reset_irq_enable <> 0

(* ---------- timers ---------- *)

let run_timer tm ~now on =
  if on && not tm.running then begin
    tm.running <- true;
    tm.start <- now;
    tm.before <- 0;
    tm.length <- timer_ticks - tm.count
  end
  else if not on then tm.running <- false

let expire t tm ~enable ~irq =
  tm.before <- tm.before + tm.length;
  tm.length <- timer_ticks - tm.count;
  if not tm.masked then tm.expired <- true;
  if t.timer_control land enable <> 0 then t.status <- t.status lor irq

(* bit 7 is "Clear Timer IRQ" (SDK): the expired flags and the timers'
   IRQ status, as MAME does; DOSBox-staging clears only the flags *)
let timer_data t ~now v =
  if v land clear_bit <> 0 then begin
    t.timer1.expired <- false;
    t.timer2.expired <- false;
    t.status <- t.status land lnot (timer1_irq lor timer2_irq)
  end
  else begin
    t.timer1.masked <- v land mask1_bit <> 0;
    t.timer2.masked <- v land mask2_bit <> 0;
    run_timer t.timer1 ~now (v land start1_bit <> 0);
    run_timer t.timer2 ~now (v land start2_bit <> 0)
  end

let timer_status t =
  let flag tm bit = if tm.expired then bit else 0 in
  let v = flag t.timer1 timer1_expired lor flag t.timer2 timer2_expired in
  if v <> 0 then v lor any_expired else v

(* ---------- reset ---------- *)

let stop_timer tm =
  tm.count <- 0;
  tm.running <- false;
  tm.masked <- false;
  tm.expired <- false

(* What a master reset (4Ch bit 0 low) sets: every GF1 register and
   every voice, as at power-on. The DRAM keeps its bytes and the board's
   mix control its value. *)
let master_reset t =
  t.status <- 0;
  t.command <- 0;
  t.voice <- 0;
  t.select <- 0;
  t.low <- 0;
  t.dram_address <- 0;
  t.dma_control <- 0;
  t.dma_flag <- false;
  t.dma_position <- 0;
  t.dma_running <- false;
  t.timer_control <- 0;
  stop_timer t.timer1;
  stop_timer t.timer2;
  t.sampling <- 0;
  t.active <- min_voices;
  Array.iteri (fun i _ -> t.voices.(i) <- Dos_gus_voice.create ()) t.voices;
  start_frames t ~now:0;
  t.irq_voice <- 0;
  refresh_voices t

(* ---------- registers ---------- *)

type register =
  | Voice_register of Dos_gus_voice.register
  | Active_voices
  | Irq_source
  | Dma_control
  | Dma_address
  | Dram_low
  | Dram_high
  | Timer_control
  | Timer1_count
  | Timer2_count
  | Sampling
  | Reset
  | Other  (* 48h and 4Bh, which do nothing here, and the undefined ones *)

let globals =
  [ (reg_dma_control, Dma_control); (reg_dma_address, Dma_address); (reg_dram_low, Dram_low);
    (reg_dram_high, Dram_high); (reg_timer_control, Timer_control);
    (reg_timer1_count, Timer1_count); (reg_timer2_count, Timer2_count);
    (reg_sampling, Sampling); (reg_reset, Reset) ]

let register ~reading s =
  let voice = if reading then s - reg_read_offset else s in
  match Dos_gus_voice.register voice with
  | Some r -> Voice_register r
  | None ->
    if voice = reg_active_voices then Active_voices
    else if reading && s = reg_irq_source then Irq_source
    else Option.value (List.assoc_opt s globals) ~default:Other

let write_register t ~now value =
  let high = value lsr byte_bits in
  match register ~reading:false t.select with
  | Active_voices ->
    (* a new count starts the frame grid again at its rate; the same count
       leaves the grid alone (DOSBox-staging), or a program writing 0Eh
       more often than a frame would hold the voices still *)
    let active = max min_voices (min max_voices ((high land voices_field) + 1)) in
    if active <> t.active then begin
      t.active <- active;
      start_frames t ~now;
      refresh_voices t
    end
  | Dma_control ->
    (* a write takes the terminal count flag down (MAME) *)
    t.dma_control <- high;
    t.dma_flag <- false;
    t.dma_running <- high land dma_enable <> 0;
    t.dma_start <- now;
    t.dma_slots <- 0
  | Dma_address -> t.dma_position <- value lsl dma_address_shift land dram_mask
  | Dram_low -> t.dram_address <- t.dram_address land lnot word_mask lor value
  | Dram_high ->
    t.dram_address <- t.dram_address land word_mask lor ((high land dram_high_mask) lsl dram_high_shift)
  | Timer_control ->
    t.timer_control <- high;
    if high land timer1_irq_enable = 0 then t.status <- t.status land lnot timer1_irq;
    if high land timer2_irq_enable = 0 then t.status <- t.status land lnot timer2_irq
  | Timer1_count -> t.timer1.count <- high
  | Timer2_count -> t.timer2.count <- high
  | Sampling -> t.sampling <- high
  | Reset ->
    let was_running = running t in
    t.reset <- high land reset_mask;
    if not (running t) then master_reset t
    else if not was_running then begin
      start_frames t ~now;
      refresh_voices t
    end
  | Voice_register r ->
    Dos_gus_voice.write t.voices.(t.voice) r value;
    refresh_voices t
  | Irq_source | Other -> ()

(* The register's 16 bits as 3X4 and 3X5 read them; [clear] for a 3X5 read,
   which takes 41h's terminal count flag (MAME). *)
let read_register t ~clear =
  let high v = v lsl byte_bits in
  match register ~reading:true t.select with
  | Dma_control ->
    let v = t.dma_control land lnot dma_tc_flag lor (if t.dma_flag then dma_tc_flag else 0) in
    if clear then begin
      t.dma_flag <- false;
      t.status <- t.status land lnot dma_irq
    end;
    high v
  | Timer_control -> high t.timer_control
  | Sampling -> high (t.sampling land lnot sampling_flag)
  | Reset -> high t.reset
  | Active_voices -> high ((t.active - 1) lor voices_read_bits)
  | Voice_register r -> Dos_gus_voice.read t.voices.(t.voice) r
  | Irq_source -> high (irq_source t ~clear)
  | Dma_address | Dram_low | Dram_high | Timer1_count | Timer2_count | Other -> unreadable

(* ---------- ports ---------- *)

let dram_byte t a = Bytes.get_uint8 t.dram (a land dram_mask)

let port_in t p =
  if p = irq_status_port then Some (irq_status t)
  else if p = timer_control_port then Some (timer_status t)
  else if p = voice_port then Some t.voice
  else if p = select_port then Some t.select
  else if p = data_low_port then Some (read_register t ~clear:false land byte_mask)
  else if p = data_high_port then Some (read_register t ~clear:true lsr byte_bits)
  else if p = dram_port then Some (dram_byte t t.dram_address)
  else None

let port_out t ~now p v =
  let v = v land byte_mask in
  if p = mix_port then (t.mix <- v; true)
  else if p = timer_control_port then (t.command <- v; true)
  else if p = timer_data_port then begin
    if t.command = timer_command then timer_data t ~now v;
    true
  end
  else if p = voice_port then (t.voice <- v land voice_mask; true)
  else if p = select_port then (t.select <- v; t.low <- 0; true)
  else if p = data_low_port then (t.low <- v; true)
  else if p = data_high_port then (write_register t ~now ((v lsl byte_bits) lor t.low); true)
  else if p = dram_port then begin
    t.on_dram now;
    Bytes.set_uint8 t.dram t.dram_address v;
    true
  end
  else false

(* ---------- time ---------- *)

let due_at t ~hz =
  let timer tm = if tm.running then expiry ~hz tm else max_int in
  let dma = if t.dma_running then slot_cycle ~hz t (t.dma_slots + 1) else max_int in
  let voices = if t.voice_due = max_int then max_int else frame_cycle ~hz t t.voice_due in
  min voices (min dma (min (timer t.timer1) (timer t.timer2)))

let next_frame t ~hz = if running t then frame_cycle ~hz t (t.frames + 1) else max_int

let frame t =
  if not (running t) then invalid_arg "Dos_gus.frame: the GF1 is in reset";
  for i = 0 to t.active - 1 do
    Dos_gus_voice.step t.voices.(i)
  done;
  t.frames <- t.frames + 1;
  if t.frames >= t.voice_due then refresh_voices t

let sounding t = t.reset land reset_sound = reset_sound

let sound_register t =
  match register ~reading:false t.select with
  | Voice_register _ | Active_voices | Reset -> true
  | Dma_control | Dma_address | Dram_low | Dram_high | Timer_control | Timer1_count
  | Timer2_count | Sampling | Irq_source | Other ->
    false

let level t =
  let left = ref 0 and right = ref 0 in
  if sounding t then
    for i = 0 to t.active - 1 do
      let l, r = Dos_gus_voice.output t.voices.(i) ~dram:t.dram in
      left := !left + l;
      right := !right + r
    done;
  (!left, !right)

let on_dram_write t f = t.on_dram <- f

let dma_unit t ~at ~to_card ~terminal value =
  (if to_card then
     let inverted =
       t.dma_control land dma_invert <> 0
       && (t.dma_control land dma_data16 = 0 || t.dma_position land 1 = 1)
     in
     t.on_dram at;
     Bytes.set_uint8 t.dram t.dma_position (if inverted then value lxor invert_bit else value));
  t.dma_position <- (t.dma_position + 1) land dram_mask;
  if terminal then begin
    t.dma_running <- false;
    t.dma_flag <- true;
    if t.dma_control land dma_tc_irq <> 0 then t.status <- t.status lor dma_irq
  end

(* every active voice moved by the frames due by [now] *)
let run_frames t ~hz ~now =
  if running t then begin
    let due = mul_div (now - t.frame_start) ~num:frame_hz_base ~den:(t.active * hz) in
    if due > t.frames then begin
      for i = 0 to t.active - 1 do
        Dos_gus_voice.run t.voices.(i) (due - t.frames)
      done;
      t.frames <- due;
      refresh_voices t
    end
  end

let advance t ~hz ~now ~dma ~mem =
  let rec timer tm ~enable ~irq =
    if tm.running && expiry ~hz tm <= now then begin
      expire t tm ~enable ~irq;
      timer tm ~enable ~irq
    end
  in
  timer t.timer1 ~enable:timer1_irq_enable ~irq:timer1_irq;
  timer t.timer2 ~enable:timer2_irq_enable ~irq:timer2_irq;
  let to_card = t.dma_control land dma_from_card = 0 in
  while t.dma_running && slot_cycle ~hz t (t.dma_slots + 1) <= now do
    t.dma_slots <- t.dma_slots + 1;
    let at = slot_cycle ~hz t t.dma_slots in
    match Dos_dma.pull dma ~mem Dos_dma.Channel3 with
    | Dos_dma.Masked -> ()
    | Dos_dma.Data { value; terminal } -> dma_unit t ~at ~to_card ~terminal value
    | Dos_dma.No_data { terminal } -> dma_unit t ~at ~to_card:false ~terminal 0
  done;
  run_frames t ~hz ~now

(* The listener's card: the registers, voices and frame grid its own, the
   DRAM shared, the DMA and the timers stopped so that nothing it runs
   writes DRAM or raises a flag of the card's. *)
let listen t ~hz ~cycle =
  let l =
    { t with voices = Array.map Dos_gus_voice.copy t.voices; dma_running = false;
             timer1 = new_timer timer1_us; timer2 = new_timer timer2_us; on_dram = ignore }
  in
  run_frames l ~hz ~now:cycle;
  l

(* In counts, not cycles: a crafted count turned into cycles could wrap.
   [tick_cycle tm k <= cycle] is [k <= floor ((cycle - start) / tick)]. *)
let in_time t ~hz ~cycle =
  let timer tm =
    (not tm.running)
    || (tm.start <= cycle
        && tm.before <= mul_div (cycle - tm.start) ~num:us_per_second ~den:(tm.us * hz))
  in
  let dma =
    (not t.dma_running)
    || (t.dma_start <= cycle
        && t.dma_slots <= mul_div (cycle - t.dma_start) ~num:dma_max_hz ~den:(dma_divisor t * hz))
  in
  let frames =
    (not (running t))
    || (t.frame_start <= cycle
        && t.frames <= mul_div (cycle - t.frame_start) ~num:frame_hz_base ~den:(t.active * hz))
  in
  timer t.timer1 && timer t.timer2 && dma && frames

(* ---------- snapshot ---------- *)

let voice_r = C.range 0 voice_mask
let reset_r = C.range 0 reset_mask
let voices_r = C.range min_voices max_voices
let length_r = C.range 1 timer_ticks

let write_timer w tm =
  C.put_u8 w ~what:"GUS timer count" C.byte tm.count;
  C.put_bool w tm.running;
  C.put w ~what:"GUS timer start" C.count tm.start;
  C.put w ~what:"GUS timer ticks" C.count tm.before;
  C.put w ~what:"GUS timer period" length_r tm.length;
  C.put_bool w tm.masked;
  C.put_bool w tm.expired

let read_timer r tm =
  tm.count <- C.get_u8 r ~what:"GUS timer count" C.byte;
  tm.running <- C.get_bool r;
  tm.start <- C.get r ~what:"GUS timer start" C.count;
  tm.before <- C.get r ~what:"GUS timer ticks" C.count;
  tm.length <- C.get r ~what:"GUS timer period" length_r;
  tm.masked <- C.get_bool r;
  tm.expired <- C.get_bool r

let write_state w t =
  let u8 what range v = C.put_u8 w ~what range v in
  u8 "GUS mix control" C.byte t.mix;
  u8 "GUS IRQ status" C.byte t.status;
  u8 "GUS timer command" C.byte t.command;
  u8 "GUS voice" voice_r t.voice;
  u8 "GUS register" C.byte t.select;
  u8 "GUS data latch" C.byte t.low;
  C.put w ~what:"GUS DRAM address" C.physical t.dram_address;
  u8 "GUS DMA control" C.byte t.dma_control;
  C.put_bool w t.dma_flag;
  C.put w ~what:"GUS DMA address" C.physical t.dma_position;
  C.put_bool w t.dma_running;
  C.put w ~what:"GUS DMA start" C.count t.dma_start;
  C.put w ~what:"GUS DMA slots" C.count t.dma_slots;
  u8 "GUS timer control" C.byte t.timer_control;
  write_timer w t.timer1;
  write_timer w t.timer2;
  u8 "GUS sampling control" C.byte t.sampling;
  u8 "GUS reset" reset_r t.reset;
  u8 "GUS voices" voices_r t.active;
  C.put w ~what:"GUS frame start" C.count t.frame_start;
  C.put w ~what:"GUS frames" C.count t.frames;
  u8 "GUS IRQ voice" voice_r t.irq_voice;
  Array.iter (Dos_gus_voice.write_state w) t.voices;
  C.put_bytes w t.dram

let read_state r =
  let t = create () in
  let u8 what range = C.get_u8 r ~what range in
  t.mix <- u8 "GUS mix control" C.byte;
  t.status <- u8 "GUS IRQ status" C.byte;
  if t.status land lnot status_bits <> 0 then C.fail "GUS IRQ status bits that cannot be set";
  t.command <- u8 "GUS timer command" C.byte;
  t.voice <- u8 "GUS voice" voice_r;
  t.select <- u8 "GUS register" C.byte;
  t.low <- u8 "GUS data latch" C.byte;
  t.dram_address <- C.get r ~what:"GUS DRAM address" C.physical;
  t.dma_control <- u8 "GUS DMA control" C.byte;
  t.dma_flag <- C.get_bool r;
  t.dma_position <- C.get r ~what:"GUS DMA address" C.physical;
  t.dma_running <- C.get_bool r;
  t.dma_start <- C.get r ~what:"GUS DMA start" C.count;
  t.dma_slots <- C.get r ~what:"GUS DMA slots" C.count;
  t.timer_control <- u8 "GUS timer control" C.byte;
  read_timer r t.timer1;
  read_timer r t.timer2;
  t.sampling <- u8 "GUS sampling control" C.byte;
  t.reset <- u8 "GUS reset" reset_r;
  t.active <- u8 "GUS voices" voices_r;
  t.frame_start <- C.get r ~what:"GUS frame start" C.count;
  t.frames <- C.get r ~what:"GUS frames" C.count;
  t.irq_voice <- u8 "GUS IRQ voice" voice_r;
  Array.iteri (fun i _ -> t.voices.(i) <- Dos_gus_voice.read_state r) t.voices;
  C.fill_bytes r t.dram;
  refresh_voices t;
  t
