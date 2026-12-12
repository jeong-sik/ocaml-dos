(* The SN76496. See dos_sn76496.mli. *)

let tones = 3
let voices = 4
let noise_voice = 3

(* A write: bit 7 selects a register (bits 6-4) and writes its low four
   bits; otherwise bits 5-0 are a tone period's high six bits. *)
let select_bit = 0x80
let register_shift = 4
let register_mask = 0x7
let low_bits = 0xF
let high_data = 0x3F
let high_data_shift = 4
let period_high = 0x3F0

type register = Period of int | Attenuation of int | Noise_control

(* Registers 0, 2, 4 are the tone periods, 1, 3, 5, 7 the attenuations, 6
   the noise control. *)
let register_of r =
  if r land 1 = 1 then Attenuation (r lsr 1)
  else if r lsr 1 = noise_voice then Noise_control
  else Period (r lsr 1)

(* Every TI-made chip counts a period of 0 as 400h. *)
let zero_period = 0x400
let max_period = 0x3FF

(* Noise control: bits 1-0 the shift rate, bit 2 white noise. Rates 0-2
   start the counter again from 32, 64, 128 ticks (the clock over 512,
   1024, 2048); rate 3 from twice tone 2's period. *)
let rate_mask = 0x3
let rate_from_tone = 0x3
let fixed_rate_shift = 5
let white_bit = 0x4

(* The shift register: a new bit enters at bit 16, the output is bit 0;
   white noise feeds back bit 2 XOR bit 3, periodic noise bit 2. From any
   17-bit value a run is, after at most two shifts, on a cycle whose
   length divides [white_cycle] or [periodic_cycle]: bits 2-16 are a
   maximal 15-bit register for white noise (0 stays 0) and a 15-bit ring
   for periodic noise, and bits 1-0 only delay its output. So a run of
   [2 + k x cycle + r] shifts ends where [2 + r] does. *)
let lfsr_reset = 0x10000
let lfsr_max = 0x1FFFF
let feedback_tap = 0x04
let white_tap = 0x08
let lfsr_lead = 2
let white_cycle = 32767
let periodic_cycle = 15

(* A voice's level: 7FFFh over the four voices, each attenuation step
   -2dB, as round(full x 10^(-n/10)); 15 is off. *)
let channel_full = 0x7FFF / voices
let off = 15

let levels =
  Array.init (off + 1) (fun n ->
      if n = off then 0
      else
        let db = -.float_of_int n /. 10. in
        Float.to_int (Float.round (float_of_int channel_full *. (10. ** db))))

type t = {
  period_regs : int array;        (* the three 10-bit tone periods as written *)
  attenuation : int array;        (* tones 0-2, then the noise *)
  mutable noise : int;            (* the noise control, 4 bits as written *)
  mutable selected : int;         (* the register a byte with bit 7 clear writes *)
  counts : int array;             (* tones 0-2, then the noise *)
  outputs : bool array;           (* tones 0-2; the noise's is bit 0 of [lfsr] *)
  mutable lfsr : int;
  mutable tick : int;
}

let create () =
  { period_regs = Array.make tones 0; attenuation = Array.make voices off; noise = 0; selected = 0;
    counts = Array.make voices 0; outputs = Array.make tones false; lfsr = lfsr_reset; tick = 0 }

let copy t =
  { t with period_regs = Array.copy t.period_regs; attenuation = Array.copy t.attenuation;
    counts = Array.copy t.counts; outputs = Array.copy t.outputs }

let tick t = t.tick

(* Three chip ticks (14.31818 MHz / 64) take sixteen PIT ticks
   (14.31818 MHz / 12). *)
let pit_ticks_per = 16
let chip_ticks_per = 3

let ticks_by ~speed cycle = cycle * chip_ticks_per / (pit_ticks_per * speed)

let tick_cycle ~speed k =
  let num = k * pit_ticks_per * speed in
  (num + chip_ticks_per - 1) / chip_ticks_per

let tone_period t c = match t.period_regs.(c) with 0 -> zero_period | p -> p

let noise_period t =
  let rate = t.noise land rate_mask in
  if rate = rate_from_tone then 2 * tone_period t (tones - 1) else 1 lsl (fixed_rate_shift + rate)

let period t v = if v = noise_voice then noise_period t else tone_period t v

let shift_lfsr t =
  let fed = t.lfsr land feedback_tap <> 0 in
  let mixed = t.noise land white_bit <> 0 && t.lfsr land white_tap <> 0 in
  t.lfsr <- (t.lfsr lsr 1) lor (if fed <> mixed then lfsr_reset else 0)

(* One tick: every counter counts down; one at 0 or below starts again
   from its period, flipping a tone's output or shifting the noise. *)
let step t =
  for v = 0 to voices - 1 do
    t.counts.(v) <- t.counts.(v) - 1;
    if t.counts.(v) <= 0 then begin
      t.counts.(v) <- period t v;
      if v = noise_voice then shift_lfsr t else t.outputs.(v) <- not t.outputs.(v)
    end
  done;
  t.tick <- t.tick + 1

(* [n] ticks of a counter at [count] with [period]: the new count and how
   many times it started again. A count of 0 or below starts again at the
   next tick. *)
let count_down ~count ~period n =
  let first = max count 1 in
  if n < first then (count - n, 0)
  else
    let rest = n - first in
    (period - (rest mod period), 1 + (rest / period))

let pull t ~tick =
  let n = tick - t.tick in
  if n < 0 then invalid_arg "Dos_sn76496.pull: a tick already counted";
  for c = 0 to tones - 1 do
    let count, starts = count_down ~count:t.counts.(c) ~period:(tone_period t c) n in
    t.counts.(c) <- count;
    if starts land 1 = 1 then t.outputs.(c) <- not t.outputs.(c)
  done;
  let count, shifts = count_down ~count:t.counts.(noise_voice) ~period:(noise_period t) n in
  t.counts.(noise_voice) <- count;
  let cycle = if t.noise land white_bit <> 0 then white_cycle else periodic_cycle in
  let shifts =
    if shifts > lfsr_lead + cycle then lfsr_lead + ((shifts - lfsr_lead) mod cycle) else shifts
  in
  for _ = 1 to shifts do
    shift_lfsr t
  done;
  t.tick <- tick

let write t ~tick v =
  pull t ~tick;
  let selects = v land select_bit <> 0 in
  if selects then t.selected <- (v lsr register_shift) land register_mask;
  match register_of t.selected with
  | Period c ->
    t.period_regs.(c) <-
      (if selects then (t.period_regs.(c) land period_high) lor (v land low_bits)
       else (t.period_regs.(c) land low_bits) lor ((v land high_data) lsl high_data_shift))
  | Attenuation c -> t.attenuation.(c) <- v land low_bits
  | Noise_control ->
    t.noise <- v land low_bits;
    t.lfsr <- lfsr_reset

let silent t = Array.for_all (fun a -> a = off) t.attenuation

let level t =
  let voice v on = if on then levels.(t.attenuation.(v)) else 0 in
  voice 0 t.outputs.(0) + voice 1 t.outputs.(1) + voice 2 t.outputs.(2)
  + voice noise_voice (t.lfsr land 1 <> 0)

(* ---------- snapshot ---------- *)

module C = Dos_snap_codec

let period_r = C.range 0 max_period
let nibble_r = C.range 0 low_bits
let register_r = C.range 0 register_mask
let tone_count_r = C.range 0 zero_period
let noise_count_r = C.range 0 (2 * zero_period)
let lfsr_r = C.range 0 lfsr_max

let count_r v = if v = noise_voice then noise_count_r else tone_count_r

let write_state w t =
  Array.iter (C.put w ~what:"SN76496 period" period_r) t.period_regs;
  Array.iter (C.put_u8 w ~what:"SN76496 attenuation" nibble_r) t.attenuation;
  C.put_u8 w ~what:"SN76496 noise control" nibble_r t.noise;
  C.put_u8 w ~what:"SN76496 selected register" register_r t.selected;
  Array.iteri (fun v n -> C.put w ~what:"SN76496 counter" (count_r v) n) t.counts;
  Array.iter (C.put_bool w) t.outputs;
  C.put w ~what:"SN76496 noise register" lfsr_r t.lfsr;
  C.put w ~what:"SN76496 tick" C.count t.tick

let read_state r t =
  let fill a get = Array.iteri (fun k _ -> a.(k) <- get k) a in
  fill t.period_regs (fun _ -> C.get r ~what:"SN76496 period" period_r);
  fill t.attenuation (fun _ -> C.get_u8 r ~what:"SN76496 attenuation" nibble_r);
  t.noise <- C.get_u8 r ~what:"SN76496 noise control" nibble_r;
  t.selected <- C.get_u8 r ~what:"SN76496 selected register" register_r;
  fill t.counts (fun v -> C.get r ~what:"SN76496 counter" (count_r v));
  fill t.outputs (fun _ -> C.get_bool r);
  t.lfsr <- C.get r ~what:"SN76496 noise register" lfsr_r;
  t.tick <- C.get r ~what:"SN76496 tick" C.count
