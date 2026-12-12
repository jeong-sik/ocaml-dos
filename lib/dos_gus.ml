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

(* 2X6 *)
let timer1_irq = 0x04
let timer2_irq = 0x08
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
let reset_irq_enable = 0x04
let reset_mask = 0x07

(* 0Eh: bits 5-0 are the voices less one, 14 to 32; the read sets bits
   7-6 *)
let min_voices = 14
let max_voices = 32
let voices_field = 0x3F
let voices_read_bits = 0xC0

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
  mutable voices : int;
}

let new_timer us =
  { us; count = 0; running = false; start = 0; before = 0; length = timer_ticks; masked = false;
    expired = false }

let create () =
  { dram = Bytes.make dram_bytes '\000'; mix = power_on_mix; status = 0; command = 0; voice = 0; select = 0;
    low = 0; dram_address = 0; dma_control = 0; dma_flag = false; dma_position = 0;
    dma_running = false; dma_start = 0; dma_slots = 0; timer_control = 0;
    timer1 = new_timer timer1_us; timer2 = new_timer timer2_us; sampling = 0; reset = 0;
    voices = min_voices }

(* [c * num / den] rounded up and down, for any [c] whose
   [(c mod den) * num] fits *)
let mul_div_up c ~num ~den = (c / den * num) + (((c mod den * num) + den - 1) / den)
let mul_div c ~num ~den = (c / den * num) + (c mod den * num / den)

let tick_cycle ~hz tm k = tm.start + mul_div_up k ~num:(tm.us * hz) ~den:us_per_second
let expiry ~hz tm = tick_cycle ~hz tm (tm.before + tm.length)

let dma_divisor t = ((t.dma_control lsr dma_rate_shift) land dma_rate_mask) + 1
let slot_cycle ~hz t k = t.dma_start + mul_div_up k ~num:(dma_divisor t * hz) ~den:dma_max_hz

(* ---------- IRQ ---------- *)

let irq_line t =
  t.status <> 0 && t.mix land latches_bit <> 0 && t.reset land reset_irq_enable <> 0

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

(* What a master reset (4Ch bit 0 low) sets: every GF1 register, as at
   power-on. The DRAM keeps its bytes and the board's mix control its
   value. *)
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
  t.voices <- min_voices

(* ---------- registers ---------- *)

type register =
  | Voice_register of int  (* 00h-0Dh *)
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
  if voice >= 0 && voice < reg_active_voices then Voice_register voice
  else if voice = reg_active_voices then Active_voices
  else if reading && s = reg_irq_source then Irq_source
  else Option.value (List.assoc_opt s globals) ~default:Other

let write_register t ~now value =
  let high = value lsr byte_bits in
  match register ~reading:false t.select with
  | Active_voices -> t.voices <- max min_voices (min max_voices ((high land voices_field) + 1))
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
    t.reset <- high land reset_mask;
    if high land reset_run = 0 then master_reset t
  | Voice_register _ -> () (* stage 6b *)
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
  | Active_voices -> high ((t.voices - 1) lor voices_read_bits)
  | Voice_register _ | Irq_source -> unreadable (* stage 6b *)
  | Dma_address | Dram_low | Dram_high | Timer1_count | Timer2_count | Other -> unreadable

(* ---------- ports ---------- *)

let dram_byte t a = Bytes.get_uint8 t.dram (a land dram_mask)

let port_in t p =
  if p = irq_status_port then Some t.status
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
  else if p = dram_port then (Bytes.set_uint8 t.dram t.dram_address v; true)
  else false

(* ---------- time ---------- *)

let due_at t ~hz =
  let timer tm = if tm.running then expiry ~hz tm else max_int in
  let dma = if t.dma_running then slot_cycle ~hz t (t.dma_slots + 1) else max_int in
  min dma (min (timer t.timer1) (timer t.timer2))

let dma_unit t ~to_card ~terminal value =
  (if to_card then
     let inverted =
       t.dma_control land dma_invert <> 0
       && (t.dma_control land dma_data16 = 0 || t.dma_position land 1 = 1)
     in
     Bytes.set_uint8 t.dram t.dma_position (if inverted then value lxor invert_bit else value));
  t.dma_position <- (t.dma_position + 1) land dram_mask;
  if terminal then begin
    t.dma_running <- false;
    t.dma_flag <- true;
    if t.dma_control land dma_tc_irq <> 0 then t.status <- t.status lor dma_irq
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
    match Dos_dma.pull dma ~mem Dos_dma.Channel3 with
    | Dos_dma.Masked -> ()
    | Dos_dma.Data { value; terminal } -> dma_unit t ~to_card ~terminal value
    | Dos_dma.No_data { terminal } -> dma_unit t ~to_card:false ~terminal 0
  done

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
  timer t.timer1 && timer t.timer2 && dma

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
  u8 "GUS voices" voices_r t.voices;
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
  t.voices <- u8 "GUS voices" voices_r;
  C.fill_bytes r t.dram;
  t
