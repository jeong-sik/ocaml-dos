(* The OPL2's voices. See dos_opl_synth.mli. *)

module T = Dos_opl_tables

type operator = Modulator | Carrier

(* Attack climbs to 0 (full volume), decay falls to the sustain level,
   sustain holds there while the key is down (EG-TYP 1) or keeps falling
   at the release rate (EG-TYP 0, manual Fig. 3-1), release falls to
   silence. *)
type stage = Attack | Decay | Sustain | Release

(* Table 3-10, when 01h bit 5 lets E0h-F5h choose *)
type wave = Sine | Half_sine | Abs_sine | Quarter_sine

type op = {
  off : int;               (* register offset: its registers are 20h + off .. E0h + off *)
  mutable trem : bool;     (* 20h bit 7 *)
  mutable vib : bool;      (* bit 6 *)
  mutable held : bool;     (* bit 5, EG-TYP *)
  mutable ksr : bool;      (* bit 4 *)
  mutable mult2 : int;     (* bits 0-3, as twice the multiple *)
  mutable ksl : int;       (* 40h bits 6-7 *)
  mutable ar : int;        (* 60h bits 4-7 *)
  mutable dr : int;        (* bits 0-3 *)
  mutable sl : int;        (* 80h bits 4-7, in envelope steps *)
  mutable rr : int;        (* bits 0-3 *)
  mutable wave : wave;     (* E0h bits 0-1 *)
  (* from these and the channel's frequency *)
  mutable level : int;     (* total level and key scale level, in envelope steps *)
  mutable rks : int;       (* rate key scaling offset, Table 3-2 *)
  mutable inc : int;       (* phase increment a sample, without vibrato *)
  (* running *)
  mutable phase : int;     (* 19 bits: one turn of the waveform *)
  mutable env : int;       (* envelope, 0..511 *)
  mutable stage : stage;
  mutable key : bool;      (* key-on as the operator saw it last *)
  mutable out : int;       (* the last output *)
  mutable out_prev : int;  (* the one before: feedback takes both *)
}

type channel = {
  m : op;
  c : op;
  mutable fnum : int;      (* A0h and B0h bits 0-1 *)
  mutable block : int;     (* B0h bits 2-4 *)
  mutable key_on : bool;   (* B0h bit 5 *)
  mutable fb : int;        (* C0h bits 1-3 *)
  mutable additive : bool; (* C0h bit 0: both operators to the output *)
}

type t = {
  regs : Dos_opl.t;
  ch : channel array;
  mutable waves : bool;    (* 01h bit 5 *)
  mutable nts : bool;      (* 08h bit 6: rate key scaling splits on F-number bit 8, not 9 *)
  mutable am_deep : bool;  (* BDh bit 7 *)
  mutable vib_deep : bool; (* BDh bit 6 *)
  mutable rhythm : bool;   (* BDh bit 5 *)
  mutable drums : int;     (* BDh bits 0-4 *)
  mutable tick : int;      (* samples made: the envelope's counter and both LFOs *)
  mutable noise : int;     (* 23-bit LFSR *)
  mutable output : int;
  mutable clipped : int;
}

let channel_count = 9
let bass_drum = 6  (* the channels rhythm mode takes: 6 bass drum, 7 hi-hat and snare, 8 tom and cymbal *)
let hat_snare = 7
let tom_cymbal = 8

(* ---------- registers ---------- *)

let reg_test = 0x01
let waves_bit = 0x20
let reg_note_sel = 0x08
let nts_bit = 0x40
let reg_mode = 0x20
let reg_level = 0x40
let reg_rates = 0x60
let reg_sustain = 0x80
let reg_fnum = 0xA0
let reg_block = 0xB0
let reg_rhythm = 0xBD
let reg_conn = 0xC0
let reg_wave = 0xE0
let op_offsets = 0x16  (* 00h-15h, of which xx6h and xx7h are gaps *)
let key_bit = 0x20

let max_env = 511
let steps_per_tl = 4      (* 0.75 dB *)
let steps_per_sl = 16     (* 3 dB *)
let sl_last = 31          (* SL 15 is 93 dB, not 45 *)
let phase_mask = 0x7FFFF  (* 19 bits *)
let index_shift = 9       (* the top 10 bits pick the point *)
let index_mask = 0x3FF
let log_per_env = 3       (* an envelope step is 8 log units *)
let max_rate = 63
let instant_attack = 60   (* Table 3-6: attack rates 60-63 take 0.00 ms *)

(* KSL's 3 dB table times 0, 1, 1/2, 2 (Table 3-4: 0, 3, 1.5, 6 dB an
   octave), in halves *)
let ksl_halves = [| 0; 2; 1; 4 |]

(* the register offset of a channel's first operator; its second is 3 on *)
let op_offset ch = ((ch / 3) * 8) + (ch mod 3)
let carrier_shift = 3

let reg t r = Dos_opl.register t.regs r

let wave_of_bits v =
  match v land 3 with
  | 0 -> Sine
  | 1 -> Half_sine
  | 2 -> Abs_sine
  | _ -> Quarter_sine

(* F-number and block as the phase generator turns them into an increment:
   one turn is 2^19, so a multiple of 1 makes F-number x 49716 / 2^(20 -
   block) Hz (ModdingWiki "OPL chip"). *)
let phase_inc ~fnum ~block ~mult2 = (((fnum lsl block) lsr 1) * mult2) lsr 1

let load_op t ch op =
  let mode = reg t (reg_mode + op.off) in
  op.trem <- mode land 0x80 <> 0;
  op.vib <- mode land 0x40 <> 0;
  op.held <- mode land 0x20 <> 0;
  op.ksr <- mode land 0x10 <> 0;
  op.mult2 <- T.multiple_x2 mode;
  let level = reg t (reg_level + op.off) in
  op.ksl <- level lsr 6;
  let rates = reg t (reg_rates + op.off) in
  op.ar <- rates lsr 4;
  op.dr <- rates land 0xF;
  let sus = reg t (reg_sustain + op.off) in
  let sl = sus lsr 4 in
  op.sl <- steps_per_sl * (if sl = 0xF then sl_last else sl);
  op.rr <- sus land 0xF;
  op.wave <- wave_of_bits (reg t (reg_wave + op.off));
  let ksl = ksl_halves.(op.ksl) * T.key_scale_level ~block:ch.block ~fnum:ch.fnum / 2 in
  op.level <- (steps_per_tl * (level land 0x3F)) + ksl;
  (* Table 3-2: block and one F-number bit make the key scaling number,
     the bit NOTE SEL picks: bit 9 (the top) at 0, bit 8 at 1. The
     manual's figure (3-1-3) and the YMF262 datasheet show the reverse;
     the chip does this, as the die-derived Nuked-OPL3 and ymfm (which
     notes the manual is reversed) both have it. KSR 0 takes the number's
     top two bits. *)
  let split = if t.nts then (ch.fnum lsr 8) land 1 else (ch.fnum lsr 9) land 1 in
  let n = (ch.block lsl 1) lor split in
  op.rks <- (if op.ksr then n else n lsr 2);
  op.inc <- phase_inc ~fnum:ch.fnum ~block:ch.block ~mult2:op.mult2

let load_channel t i =
  let ch = t.ch.(i) in
  let b = reg t (reg_block + i) in
  ch.fnum <- ((b land 3) lsl 8) lor reg t (reg_fnum + i);
  ch.block <- (b lsr 2) land 7;
  ch.key_on <- b land key_bit <> 0;
  let c = reg t (reg_conn + i) in
  ch.fb <- (c lsr 1) land 7;
  ch.additive <- c land 1 <> 0;
  load_op t ch ch.m;
  load_op t ch ch.c

(* BDh bits 4..0: bass drum (both operators of channel 6), snare (7's
   second), tom (8's first), cymbal (8's second), hi-hat (7's first),
   Table 3-9 *)
let bd_bit = 0x10
let sd_bit = 0x08
let tom_bit = 0x04
let tc_bit = 0x02
let hh_bit = 0x01

let drum t bit = t.rhythm && t.drums land bit <> 0

let key_of t i which =
  let ch = t.ch.(i) in
  let d =
    match i, which with
    | 6, (Modulator | Carrier) -> drum t bd_bit
    | 7, Modulator -> drum t hh_bit
    | 7, Carrier -> drum t sd_bit
    | 8, Modulator -> drum t tom_bit
    | 8, Carrier -> drum t tc_bit
    | _, (Modulator | Carrier) -> false
  in
  ch.key_on || d

(* A rising key starts the attack from the envelope where it is, at phase
   0; a falling one starts the release. *)
let set_key op on =
  if on && not op.key then begin
    op.stage <- Attack;
    op.phase <- 0
  end
  else if (not on) && op.key then op.stage <- Release;
  op.key <- on

let follow_keys t =
  Array.iteri
    (fun i ch ->
      set_key ch.m (key_of t i Modulator);
      set_key ch.c (key_of t i Carrier))
    t.ch

let load_globals t =
  t.waves <- reg t reg_test land waves_bit <> 0;
  t.nts <- reg t reg_note_sel land nts_bit <> 0;
  let bd = reg t reg_rhythm in
  t.am_deep <- bd land 0x80 <> 0;
  t.vib_deep <- bd land 0x40 <> 0;
  t.rhythm <- bd land 0x20 <> 0;
  t.drums <- bd land 0x1F

let bit n v = (v lsr n) land 1

(* ---------- time ---------- *)

(* The noise: x^23 + x^9 + 1, one step a sample, from 1 at sample 0. *)
let noise_bits = 23
let noise_tap = 9
let noise_seed = 1

let noise_step v =
  let b = bit (noise_bits - 1) v lxor bit (noise_tap - 1) v in
  ((v lsl 1) lor b) land ((1 lsl noise_bits) - 1)

(* The noise at sample [n] without walking there. A step is linear over
   GF(2): column j of its matrix is the image of bit j, so [n] steps are
   the matrix to the power [n], found by squaring in about log2 n
   products of 23 x 23 bit matrices. *)
let noise_at n =
  let apply m v =
    let r = ref 0 in
    for j = 0 to noise_bits - 1 do
      if bit j v = 1 then r := !r lxor m.(j)
    done;
    !r
  in
  let after a b = Array.map (apply a) b in
  let rec power acc m n =
    if n = 0 then acc else power (if n land 1 = 1 then after m acc else acc) (after m m) (n lsr 1)
  in
  let identity = Array.init noise_bits (fun j -> 1 lsl j) in
  let step = Array.init noise_bits (fun j -> noise_step (1 lsl j)) in
  apply (power identity step n) noise_seed

let new_op off =
  { off; trem = false; vib = false; held = false; ksr = false; mult2 = 1; ksl = 0; ar = 0; dr = 0;
    sl = 0; rr = 0; wave = Sine; level = 0; rks = 0; inc = 0; phase = 0; env = max_env;
    stage = Release; key = false; out = 0; out_prev = 0 }

(* The sample counter is the chip's sample index from cycle 0, so where
   sound starts does not move the envelope's step pattern, the LFOs or
   the noise. *)
let create regs ~tick =
  let ch =
    Array.init channel_count (fun i ->
        let off = op_offset i in
        { m = new_op off; c = new_op (off + carrier_shift); fnum = 0; block = 0; key_on = false;
          fb = 0; additive = false })
  in
  let t =
    { regs; ch; waves = false; nts = false; am_deep = false; vib_deep = false; rhythm = false;
      drums = 0; tick; noise = noise_at tick; output = 0; clipped = 0 }
  in
  load_globals t;
  for i = 0 to channel_count - 1 do load_channel t i done;
  (* held keys stay held: no edge, so no attack *)
  Array.iteri
    (fun i ch ->
      ch.m.key <- key_of t i Modulator;
      ch.c.key <- key_of t i Carrier)
    t.ch;
  t

(* The channel an operator register offset belongs to: 00h-02h are the
   first operators of channels 0-2, 03h-05h their second, and so on in
   rows of 8. *)
let channel_of_offset off =
  let row = off lsr 3 and col = off land 7 in
  if off >= op_offsets || col >= 6 then None else Some ((row * 3) + (col mod 3))

let written t r =
  if r = reg_test || r = reg_note_sel || r = reg_rhythm then begin
    load_globals t;
    for i = 0 to channel_count - 1 do load_channel t i done;
    follow_keys t
  end
  else if (r >= reg_mode && r < reg_fnum) || (r >= reg_wave && r < reg_wave + op_offsets) then
    match channel_of_offset (r land 0x1F) with
    | None -> ()
    | Some i -> load_channel t i
  else if (r >= reg_fnum && r < reg_fnum + channel_count)
          || (r >= reg_block && r < reg_block + channel_count)
          || (r >= reg_conn && r < reg_conn + channel_count) then begin
    load_channel t (r land 0xF);
    follow_keys t
  end

(* ---------- one sample ---------- *)

(* The LFOs run off the sample counter. Vibrato: 8 positions of 1024
   samples (6.1 Hz; the manual gives 6.4 Hz at 3.6 MHz). Tremolo: a
   triangle of 210 positions of 64 samples (3.7 Hz), 0..26 steps deep
   (4.875 dB, "4.8 dB") or a quarter of that ("1 dB"). *)
let vib_shift = 10
let am_shift = 6
let am_positions = 210
let am_half = 105

let tremolo t =
  let p = (t.tick lsr am_shift) mod am_positions in
  let tri = if p < am_half then p else am_positions - 1 - p in
  if t.am_deep then tri lsr 2 else tri lsr 4

(* The F-number moved by vibrato: its top three bits, over the eight
   positions 0, 1/2, 1, 1/2, 0, -1/2, -1, -1/2 and halved again when
   shallow: 1/128 of the F-number at most, about 14 cents (7 shallow). *)
let vib_fnum t fnum =
  let pos = (t.tick lsr vib_shift) land 7 in
  let top = fnum lsr 7 in
  let shallow = if t.vib_deep then 0 else 1 in
  let d =
    match pos land 3 with
    | 0 -> 0
    | 2 -> top lsr shallow
    | _ -> top lsr (1 + shallow)
  in
  if pos < 4 then fnum + d else fnum - d

(* The sign applies before the exponent's shift, which rounds down: +112
   mirrors to -113 where the bits shifted out were not all 0. *)
let signed l negative = T.exp_out l ~negative

let op_output t op ~index ~atten =
  if atten >= max_env then 0
  else
    let p = index land index_mask in
    let negative = p land 0x200 <> 0 and mirrored = p land 0x100 <> 0 in
    let quarter = if mirrored then 0xFF - (p land 0xFF) else p land 0xFF in
    let env = atten lsl log_per_env in
    match (if t.waves then op.wave else Sine) with
    | Sine -> signed (T.log_sin quarter + env) negative
    | Half_sine -> if negative then 0 else signed (T.log_sin quarter + env) false
    | Abs_sine -> signed (T.log_sin quarter + env) false
    | Quarter_sine -> if mirrored then 0 else signed (T.log_sin (p land 0xFF) + env) false

let atten op ~am = min max_env (op.env + op.level + if op.trem then am else 0)
let index op = op.phase lsr index_shift

let emit op v =
  op.out_prev <- op.out;
  op.out <- v;
  v

(* Feedback adds the mean of the first operator's last two outputs times
   the factor of Table 3-8 (pi/16 .. 4pi): a full output (about 4096) is
   two turns, 2048 phase units, so the mean shifted by 9 - fb. *)
let feedback_shift = 9

let melodic t ch ~am =
  let m = ch.m and c = ch.c in
  let fb = if ch.fb = 0 then 0 else (m.out + m.out_prev) asr (feedback_shift - ch.fb) in
  let mo = emit m (op_output t m ~index:(index m + fb) ~atten:(atten m ~am)) in
  if ch.additive then mo + emit c (op_output t c ~index:(index c) ~atten:(atten c ~am))
  else emit c (op_output t c ~index:(index c + mo) ~atten:(atten c ~am))

(* Rhythm mode's three noisy drums take their phase from bits of the
   hi-hat's and the cymbal's operator phases and the noise generator, as
   the YM2413 measurements (github.com/andete/ym2413, results/rhythm)
   give them. The sources part in three places; each choice takes the
   two that agree:
   - the phase select's middle term is hi-hat bit 3 xor cymbal bit 5, as
     those measurements and Nuked-OPL3's die-derived logic have it; ymfm
     takes hi-hat bit 3 alone;
   - the cymbal's phase is 100h, the waveform's peak, as the measurements
     and ymfm have it (the test matches ymfm's cymbal level); Nuked-OPL3
     has 80h, 3 dB lower;
   - noise bit 1 gives the hi-hat D0h when the select is 0, and the
     snare 100h when hi-hat bit 8 is 0, as the measurements and
     Nuked-OPL3 have it. ymfm's noise generator
     is another recurrence, so against it the polarity of a random bit
     cannot be told.
   The bass drum and the tom are ordinary operators. *)
let rhythm_sum t ~am =
  let bd = t.ch.(bass_drum) and hs = t.ch.(hat_snare) and tt = t.ch.(tom_cymbal) in
  let hh = index hs.m land index_mask and tc = index tt.c land index_mask in
  let noise = t.noise land 1 in
  let rm = (bit 2 hh lxor bit 7 hh) lor (bit 3 hh lxor bit 5 tc) lor (bit 3 tc lxor bit 5 tc) in
  let hh_index = (rm lsl 9) lor if rm lxor noise = 1 then 0xD0 else 0x34 in
  let sd_index = (bit 8 hh lsl 9) lor ((bit 8 hh lxor noise) lsl 8) in
  let tc_index = (rm lsl 9) lor 0x100 in
  let fb = if bd.fb = 0 then 0 else (bd.m.out + bd.m.out_prev) asr (feedback_shift - bd.fb) in
  let bm = emit bd.m (op_output t bd.m ~index:(index bd.m + fb) ~atten:(atten bd.m ~am)) in
  let bass =
    emit bd.c (op_output t bd.c ~index:(index bd.c + if bd.additive then 0 else bm) ~atten:(atten bd.c ~am))
  in
  let one op i = emit op (op_output t op ~index:i ~atten:(atten op ~am)) in
  bass + one hs.m hh_index + one hs.c sd_index + one tt.m (index tt.m) + one tt.c tc_index

(* A register's rate (0-15) as the envelope runs it: four times it plus
   the key scaling offset; 0 stays 0, an envelope that never moves. *)
let env_rate op r = if r = 0 then 0 else min max_rate ((r lsl 2) + op.rks)

let rise t op r =
  let n = T.rate_steps ~rate:(env_rate op r) ~counter:t.tick in
  if n > 0 then op.env <- min max_env (op.env + n)

let step_env t op =
  match op.stage with
  | Attack ->
    let r = env_rate op op.ar in
    if r >= instant_attack then op.env <- 0
    else begin
      (* exponential: each step closes an eighth (times the steps) of the
         distance to 0 *)
      let n = T.rate_steps ~rate:r ~counter:t.tick in
      if n > 0 then op.env <- op.env + ((lnot op.env * n) asr 3)
    end;
    if op.env <= 0 then begin
      op.env <- 0;
      op.stage <- Decay
    end
  | Decay -> if op.env >= op.sl then op.stage <- Sustain else rise t op op.dr
  | Sustain -> if not op.held then rise t op op.rr
  | Release -> if op.env < max_env then rise t op op.rr

let step_phase t ch op =
  let inc =
    if op.vib then phase_inc ~fnum:(vib_fnum t ch.fnum) ~block:ch.block ~mult2:op.mult2 else op.inc
  in
  op.phase <- (op.phase + inc) land phase_mask

let step_noise t = t.noise <- noise_step t.noise

let sample_max = 32767
let sample_min = -32768

(* The DAC takes a 10-bit mantissa with its sign and a 3-bit exponent: a
   value keeps its top 10 bits, the rest go. *)
let dac v =
  let e = ref 0 in
  while v asr !e > 511 || v asr !e < -512 do incr e done;
  (v asr !e) lsl !e

let rhythm_gain = 2  (* the drums come out twice, 6 dB up *)

let sample t =
  let am = tremolo t in
  let sum = ref 0 in
  let melodic_channels = if t.rhythm then bass_drum else channel_count in
  for i = 0 to melodic_channels - 1 do sum := !sum + melodic t t.ch.(i) ~am done;
  if t.rhythm then sum := !sum + (rhythm_gain * rhythm_sum t ~am);
  let v =
    if !sum > sample_max then (t.clipped <- t.clipped + 1; sample_max)
    else if !sum < sample_min then (t.clipped <- t.clipped + 1; sample_min)
    else !sum
  in
  t.output <- dac v;
  for i = 0 to channel_count - 1 do
    let ch = t.ch.(i) in
    step_phase t ch ch.m;
    step_phase t ch ch.c;
    step_env t ch.m;
    step_env t ch.c
  done;
  step_noise t;
  t.tick <- t.tick + 1

let output t = t.output
let clipped t = t.clipped

let envelope t ~channel which =
  if channel < 0 || channel >= channel_count then None
  else
    let ch = t.ch.(channel) in
    match which with
    | Modulator -> Some ch.m.env
    | Carrier -> Some ch.c.env
