module C = Dos_snap_codec

(* The two control registers, 00h (wave) and 0Dh (volume). *)
let stopped = 0x01 (* the GF1 sets it at a limit; a program may write it *)
let stop = 0x02
let halted = stopped lor stop
let data16 = 0x04 (* 00h: 16-bit samples *)
let rollover = 0x04 (* 0Dh: the wave runs on past its end *)
let loop = 0x08
let bidirectional = 0x10
let irq_enable = 0x20
let decreasing = 0x40
let irq_pending = 0x80
let control_bits = 0x7F
let irq_on_write = irq_pending lor irq_enable

(* Both counters count 1/512 of their unit. The wave: a 20-bit address
   and the fraction, its registers' high word bits 12-0 over a whole low
   word. The volume: 12 bits and the fraction; 09h holds them in bits
   15-4, 07h and 08h the top eight. *)
let fraction_bits = 9
let fraction_mask = (1 lsl fraction_bits) - 1
let wave_mask = (1 lsl (20 + fraction_bits)) - 1
let high_shift = 16
let high_mask = 0x1FFF
let word_mask = 0xFFFF
let volume_levels = 1 lsl 12
let volume_mask = (volume_levels lsl fraction_bits) - 1
let volume_shift = 4

(* 06h: bits 5-0 a step, bits 7-6 how often: every frame, 8th, 64th or
   512th *)
let rate_steps = 0x3F
let rate_shift = 6
let rate_divisor_bits = 3

let pan_mask = 0x0F
let pan_middle = 7
let byte_bits = 8
let byte_mask = 0xFF

(* DRAM: 1MB; a 16-bit sample is the word at bits 16-0 of its address in
   the 256KB bank of bits 19-18 *)
let address_mask = 0xFFFFF
let bank_bits = 0xC0000
let word_index_mask = 0x1FFFF
let sample8_shift = 8

(* Levels as Q16: 0.0235 dB a volume step below full scale, built by
   dividing down from the top as MAME and DOSBox-staging do; volume 0 is
   silent. *)
let unity = 65536
let level_shift = 16
let volume_step = 1.002709201

let volume_table =
  let table = Array.make volume_levels 0 in
  let level = ref 1.0 in
  for i = volume_levels - 1 downto 1 do
    table.(i) <- Float.to_int (Float.round (!level *. Float.of_int unity));
    level := !level /. volume_step
  done;
  table

(* Constant power: pan p at the angle (n + 1) pi / 4, n = (p - 7) / 7 left
   of the middle and (p - 7) / 8 right of it (DOSBox-staging); cos and sin
   as Q16, written out so every build has the same levels. *)
let pan_left =
  [| 65536; 65124; 63893; 61858; 59046; 55491; 51238; 46341; 41576; 36410; 30893; 25080; 19024;
     12785; 6424; 0 |]

let pan_right =
  [| 0; 7338; 14583; 21645; 28435; 34867; 40861; 46341; 50660; 54491; 57798; 60547; 62714; 64277;
     65220; 65536 |]

type counter = {
  mask : int;
  mutable control : int;  (* bits 6-0 *)
  mutable irq : bool;     (* bit 7 *)
  mutable pos : int;
  mutable start : int;
  mutable finish : int;
  mutable inc : int;
}

type t = {
  wave : counter;
  volume : counter;
  mutable frequency : int;  (* 01h as written *)
  mutable rate : int;       (* 06h *)
  mutable ramp_start : int; (* 07h *)
  mutable ramp_end : int;   (* 08h *)
  mutable pan : int;
}

type register =
  | Wave_control
  | Frequency
  | Start_high
  | Start_low
  | End_high
  | End_low
  | Ramp_rate
  | Ramp_start
  | Ramp_end
  | Volume
  | Position_high
  | Position_low
  | Pan
  | Volume_control

let register = function
  | 0x00 -> Some Wave_control
  | 0x01 -> Some Frequency
  | 0x02 -> Some Start_high
  | 0x03 -> Some Start_low
  | 0x04 -> Some End_high
  | 0x05 -> Some End_low
  | 0x06 -> Some Ramp_rate
  | 0x07 -> Some Ramp_start
  | 0x08 -> Some Ramp_end
  | 0x09 -> Some Volume
  | 0x0A -> Some Position_high
  | 0x0B -> Some Position_low
  | 0x0C -> Some Pan
  | 0x0D -> Some Volume_control
  | _ -> None

let new_counter mask =
  { mask; control = stopped; irq = false; pos = 0; start = 0; finish = 0; inc = 0 }

let create () =
  { wave = new_counter wave_mask; volume = new_counter volume_mask; frequency = 0; rate = 0;
    ramp_start = 0; ramp_end = 0; pan = pan_middle }

let copy_counter c = { c with mask = c.mask }
let copy t = { t with wave = copy_counter t.wave; volume = copy_counter t.volume }

(* ---------- registers ---------- *)

let ramp_increment rate =
  ((rate land rate_steps) lsl fraction_bits) lsr (rate_divisor_bits * (rate lsr rate_shift))

let ramp_position b = (b lsl volume_shift) lsl fraction_bits
let set_high pos v = pos land word_mask lor ((v land high_mask) lsl high_shift)
let set_low pos v = pos land lnot word_mask lor (v land word_mask)

let write_control c b =
  c.control <- b land control_bits;
  c.irq <- b land irq_on_write = irq_on_write

let write t r v =
  let high = (v lsr byte_bits) land byte_mask in
  match r with
  | Wave_control -> write_control t.wave high
  | Frequency ->
    t.frequency <- v land word_mask;
    t.wave.inc <- t.frequency lsr 1
  | Start_high -> t.wave.start <- set_high t.wave.start v
  | Start_low -> t.wave.start <- set_low t.wave.start v
  | End_high -> t.wave.finish <- set_high t.wave.finish v
  | End_low -> t.wave.finish <- set_low t.wave.finish v
  | Ramp_rate ->
    t.rate <- high;
    t.volume.inc <- ramp_increment high
  | Ramp_start ->
    t.ramp_start <- high;
    t.volume.start <- ramp_position high
  | Ramp_end ->
    t.ramp_end <- high;
    t.volume.finish <- ramp_position high
  | Volume -> t.volume.pos <- ((v land word_mask) lsr volume_shift) lsl fraction_bits
  | Position_high -> t.wave.pos <- set_high t.wave.pos v
  | Position_low -> t.wave.pos <- set_low t.wave.pos v
  | Pan -> t.pan <- high land pan_mask
  | Volume_control -> write_control t.volume high

let read_control c = c.control lor (if c.irq then irq_pending else 0)

let read t r =
  match r with
  | Wave_control -> read_control t.wave lsl byte_bits
  | Frequency -> t.frequency
  | Start_high -> t.wave.start lsr high_shift
  | Start_low -> t.wave.start land word_mask
  | End_high -> t.wave.finish lsr high_shift
  | End_low -> t.wave.finish land word_mask
  | Ramp_rate -> t.rate lsl byte_bits
  | Ramp_start -> t.ramp_start lsl byte_bits
  | Ramp_end -> t.ramp_end lsl byte_bits
  | Volume -> (t.volume.pos lsr fraction_bits) lsl volume_shift
  | Position_high -> t.wave.pos lsr high_shift
  | Position_low -> t.wave.pos land word_mask
  | Pan -> t.pan lsl byte_bits
  | Volume_control -> read_control t.volume lsl byte_bits

let wave_irq t = t.wave.irq
let volume_irq t = t.volume.irq

let clear_irqs t =
  t.wave.irq <- false;
  t.volume.irq <- false

(* ---------- frames ---------- *)

let is_halted c = c.control land halted <> 0
let is_down c = c.control land decreasing <> 0

(* The wave runs on past its end: the volume control's rollover without a
   wave loop. Frames change neither bit. *)
let rolls t = t.volume.control land rollover <> 0 && t.wave.control land loop = 0

(* One frame of a counter. The move, and what happens at a limit, are
   values decided before anything is written; the position is written
   once, at the end.

   A counter with bit 0 or 1 set keeps still. Any other counter moves by
   its increment toward the limit ahead of it: the end going up, the
   start going down (bit 6). Short of that limit it simply takes the new
   position. On or past it, by an overshoot of zero or more, it raises
   its IRQ flag if bit 5 asks and then does one of three things. With
   bit 3 it loops and keeps the overshoot: it comes back in from the
   other limit, or with bit 4 it turns round and comes back from the
   limit it hit. A rolling wave (rollover without a loop: the SDK puts
   the loop first) keeps the moved position, so it flags again on every
   frame it stays past the end. Otherwise it stops on the limit with bit
   0, as the GF1 does. Every position wraps at the counter's width.

   The outcome matches DOSBox-staging, compared for behaviour only; this
   code was written from the SDK 2.10 and a behaviour spec. *)

type heading = Up | Down

let heading_of c = if is_down c then Down else Up
let turn = function Up -> Down | Down -> Up

let steer control = function
  | Up -> control land lnot decreasing
  | Down -> control lor decreasing

(* Where a frame's move puts a counter against the limit it heads for. *)
type move =
  | Short of int  (* the new position, the limit not yet met *)
  | Reached of { moved : int; limit : int; over : int }  (* [over] >= 0 *)

(* What a counter that met its limit does with it. *)
type at_limit =
  | Loop_from of heading * int
  | Roll_on of int
  | Stop_at of int

let advance c =
  let moved, limit, over =
    match heading_of c with
    | Up ->
      let m = c.pos + c.inc in
      (m, c.finish, m - c.finish)
    | Down ->
      let m = c.pos - c.inc in
      (m, c.start, c.start - m)
  in
  if over < 0 then Short moved else Reached { moved; limit; over }

let choose c ~roll ~moved ~limit ~over =
  if c.control land loop <> 0 then begin
    let ahead = heading_of c in
    let next = if c.control land bidirectional <> 0 then turn ahead else ahead in
    Loop_from (next, match next with Up -> c.start + over | Down -> c.finish - over)
  end
  else if roll then Roll_on moved
  else Stop_at limit

(* Sets the control bits an action leaves; returns where it lands. *)
let settle c = function
  | Loop_from (h, p) ->
    c.control <- steer c.control h;
    p
  | Roll_on p -> p
  | Stop_at p ->
    c.control <- c.control lor stopped;
    p

let step_counter c ~roll =
  if not (is_halted c) then begin
    let landed =
      match advance c with
      | Short p -> p
      | Reached { moved; limit; over } ->
        let action = choose c ~roll ~moved ~limit ~over in
        if c.control land irq_enable <> 0 then c.irq <- true;
        settle c action
    in
    c.pos <- landed land c.mask
  end

let step t =
  step_counter t.wave ~roll:(rolls t);
  step_counter t.volume ~roll:false

(* The frame (from 1) at which [c], moving, first reaches the limit ahead;
   [max_int] if it never does. *)
let first_limit c =
  let gap = if is_down c then c.pos - c.start else c.finish - c.pos in
  if gap <= 0 then 1 else if c.inc = 0 then max_int else (gap + c.inc - 1) / c.inc

(* How many frames [c] moves by its increment alone: no limit that loops,
   stops or newly flags, and no wrap. Rolling on with its flag up or off
   changes nothing else, so it is quiet until the wrap. *)
let quiet c ~roll =
  if is_halted c then max_int
  else if roll && (c.irq || c.control land irq_enable = 0) then
    if c.inc = 0 then max_int else (if is_down c then c.pos else c.mask - c.pos) / c.inc
  else first_limit c - 1

let glide c n =
  if not (is_halted c) then c.pos <- (if is_down c then c.pos - (n * c.inc) else c.pos + (n * c.inc))

(* Each pass moves k + 1 >= 1 frames, so [run t n] takes at most n passes
   whatever a guest wrote: [first_limit] is at least 1 and every position
   stays within its mask (the registers mask it, [glide] stays inside
   [quiet], the record checks it), so no [quiet] is negative. *)
let run t n =
  let roll = rolls t in
  let rec go n =
    if n > 0 then begin
      let k = min (quiet t.wave ~roll) (quiet t.volume ~roll:false) in
      if k >= n then begin
        glide t.wave n;
        glide t.volume n
      end
      else begin
        glide t.wave k;
        glide t.volume k;
        step t;
        go (n - k - 1)
      end
    end
  in
  go n

let frames_to_irq t =
  let next c =
    if is_halted c || c.irq || c.control land irq_enable = 0 then max_int else first_limit c
  in
  match min (next t.wave) (next t.volume) with
  | f when f = max_int -> None
  | f -> Some f

(* ---------- output ---------- *)

let sample t ~dram a =
  let a = a land address_mask in
  if t.wave.control land data16 <> 0 then
    Bytes.get_int16_le dram (a land bank_bits lor ((a land word_index_mask) lsl 1))
  else (Bytes.get_int8 dram a) lsl sample8_shift

let output t ~dram =
  let a = t.wave.pos lsr fraction_bits in
  let s0 = sample t ~dram a in
  let s = s0 + (((sample t ~dram (a + 1) - s0) * (t.wave.pos land fraction_mask)) asr fraction_bits) in
  let v = (s * volume_table.(t.volume.pos lsr fraction_bits)) asr level_shift in
  ((v * pan_left.(t.pan)) asr level_shift, (v * pan_right.(t.pan)) asr level_shift)

(* ---------- snapshot ---------- *)

let control_r = C.range 0 control_bits
let pan_r = C.range 0 pan_mask

let write_counter w c ~what =
  C.put_u8 w ~what:(what ^ " control") control_r c.control;
  C.put_bool w c.irq;
  C.put w ~what:(what ^ " position") (C.range 0 c.mask) c.pos

let read_counter r c ~what =
  c.control <- C.get_u8 r ~what:(what ^ " control") control_r;
  c.irq <- C.get_bool r;
  c.pos <- C.get r ~what:(what ^ " position") (C.range 0 c.mask)

let write_state w t =
  write_counter w t.wave ~what:"GUS wave";
  C.put w ~what:"GUS wave start" (C.range 0 wave_mask) t.wave.start;
  C.put w ~what:"GUS wave end" (C.range 0 wave_mask) t.wave.finish;
  C.put w ~what:"GUS frequency" C.word t.frequency;
  write_counter w t.volume ~what:"GUS volume";
  C.put_u8 w ~what:"GUS ramp rate" C.byte t.rate;
  C.put_u8 w ~what:"GUS ramp start" C.byte t.ramp_start;
  C.put_u8 w ~what:"GUS ramp end" C.byte t.ramp_end;
  C.put_u8 w ~what:"GUS pan" pan_r t.pan

let read_state r =
  let t = create () in
  read_counter r t.wave ~what:"GUS wave";
  t.wave.start <- C.get r ~what:"GUS wave start" (C.range 0 wave_mask);
  t.wave.finish <- C.get r ~what:"GUS wave end" (C.range 0 wave_mask);
  t.frequency <- C.get r ~what:"GUS frequency" C.word;
  t.wave.inc <- t.frequency lsr 1;
  read_counter r t.volume ~what:"GUS volume";
  t.rate <- C.get_u8 r ~what:"GUS ramp rate" C.byte;
  t.volume.inc <- ramp_increment t.rate;
  t.ramp_start <- C.get_u8 r ~what:"GUS ramp start" C.byte;
  t.volume.start <- ramp_position t.ramp_start;
  t.ramp_end <- C.get_u8 r ~what:"GUS ramp end" C.byte;
  t.volume.finish <- ramp_position t.ramp_end;
  t.pan <- C.get_u8 r ~what:"GUS pan" pan_r;
  t
