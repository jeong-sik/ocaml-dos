(* A Sound Blaster 2.0, Pro 2 or 16 DSP, and the mixers of the Pro 2 and
   the 16, as a DOS game probes and drives them. See dos_sb.mli. *)

let reset_port = 0x226
let read_data_port = 0x22A
let write_port = 0x22C
let read_status_port = 0x22E

(* [hz] is the CPU's cycles per second (Dos_ports.cpu_hz). *)
let us_per_second = 1_000_000
let cycles_of_us ~hz us = us * hz / us_per_second

(* DOSBox dsp_do_reset: AAh 20µs after the reset bit drops. *)
let reset_delay_us = 20
let ready_byte = 0xAA

(* DOSBox command 0F2h: the IRQ follows 10µs later. *)
let trigger_delay_us = 10

(* DSP 2.01-3.xx status bytes (86Box sb_read): bit 7 is the flag, the
   other bits read 0101010b. A DSP still in reset reads FFh on 22Ch. *)
let status_clear = 0x2A
let status_set = 0xAA
let status_in_reset = 0xFF

(* 226h is write-only (DOSBox read_sb). *)
let reset_port_read = 0xFF

(* After a reset: DOSBox plays at 22050 Hz, the nearest time constant is
   D3h (45µs a byte); 86Box sets the auto-init length to 7FFFh + 1. *)
let default_time_constant = 0xD3
let default_block = 0x8000


(* 20h: DOSBox answers 7Fh, "silent input". *)
let adc_silence = 0x7F
let speaker_on_answer = 0xFF
let speaker_off_answer = 0x00
let undocumented_answer = 0x00

(* An 8-bit sample is unsigned: 80h is an 8-bit sample at rest, and the
   ADPCM decoder's start. A DAC value is a signed 16-bit level: an 8-bit
   sample v plays as (v - 80h) x 256, so a 16-bit sample can play as
   itself. [dac_rest] is the 16-bit level at rest. *)
let u8_center = 0x80
let u8_to_16_shift = 8
let of_u8 v = (v - u8_center) lsl u8_to_16_shift
let dac_rest = 0

(* The SB16's other sample forms: a signed byte, and a 16-bit word,
   signed or unsigned (Creative's Guide, Bxh: the signed 0000h and the
   unsigned 8000h are the minimum amplitude). *)
let s8_sign = 0x80
let s16_sign = 0x8000
let of_s8 v = ((v lxor s8_sign) - s8_sign) lsl u8_to_16_shift
let of_s16 v = (v lxor s16_sign) - s16_sign
let of_u16 v = v - s16_sign

let length_of lo hi = 1 + lo + (hi lsl 8)

(* What one DMA unit holds: one 8-bit sample, the ADPCM codes of 2, 3 or
   4 samples, or on the SB16 a signed byte or a 16-bit word. DOSBox takes
   ADPCM bytes at the sample rate over that many (dma.mul); the reference
   byte of 75h, 77h, 17h and the auto-init forms is the block's first
   byte and takes its turn like the rest. *)
type format = Pcm8 | Adpcm4 | Adpcm26 | Adpcm2 | Pcm8_signed | Pcm16 | Pcm16_unsigned

(* The first [old_formats] are the SB 2.0's and the Pro 2's, numbered as
   their snapshots number them. *)
let formats = [| Pcm8; Adpcm4; Adpcm26; Adpcm2; Pcm8_signed; Pcm16; Pcm16_unsigned |]
let old_formats = 4

let format_index = function
  | Pcm8 -> 0 | Adpcm4 -> 1 | Adpcm26 -> 2 | Adpcm2 -> 3 | Pcm8_signed -> 4 | Pcm16 -> 5
  | Pcm16_unsigned -> 6

let samples_per_unit = function
  | Pcm8 | Pcm8_signed | Pcm16 | Pcm16_unsigned -> 1 | Adpcm4 -> 2 | Adpcm26 -> 3 | Adpcm2 -> 4

(* An 8-bit unit comes through DMA 1, a 16-bit one through DMA 5. *)
type width = Bits8 | Bits16

let width = function
  | Pcm8 | Pcm8_signed | Adpcm4 | Adpcm26 | Adpcm2 -> Bits8
  | Pcm16 | Pcm16_unsigned -> Bits16

(* A PCM unit's DAC level; an ADPCM format's byte here is its reference. *)
let pcm_level format v =
  match format with
  | Pcm8 | Adpcm4 | Adpcm26 | Adpcm2 -> of_u8 v
  | Pcm8_signed -> of_s8 v
  | Pcm16 -> of_s16 v
  | Pcm16_unsigned -> of_u16 v

(* ---------- ADPCM (RFC 0008) ---------- *)

(* A code is a sign bit over a magnitude m. In step row [row] the
   reference moves by ((2m + 1) << row) >> 1, down when the sign is set,
   and stays within 0..255. A magnitude of 0 moves the row down one (not
   below 0); one in the code's top range moves it up one (not past the
   last row). These are the rows of MAME's sblaster.cpp adpcm_decode
   tables. DOSBox-staging's soundblaster.cpp differs in its last rows:
   one 2-bit entry (+6 where its own negative twin is -16) and the whole
   2.6-bit row (5, 15, 25, 35 where the rows before it give 8, 24, 40,
   56). *)
type adpcm_code = {
  sign : int;     (* the sign bit of a code *)
  rows : int;     (* step rows *)
  rise : int;     (* magnitudes from this one up move the row up *)
}

let adpcm4 = { sign = 0x8; rows = 4; rise = 5 }
let adpcm26 = { sign = 0x4; rows = 5; rise = 3 }
let adpcm2 = { sign = 0x2; rows = 6; rise = 1 }

let sample_max = 0xFF

(* One code against the reference and row: the new reference and row. *)
let adpcm_step k ~reference ~row code =
  let m = code land (k.sign - 1) in
  let delta = (((2 * m) + 1) lsl row) lsr 1 in
  let v = if code land k.sign <> 0 then reference - delta else reference + delta in
  let row =
    if m = 0 then max 0 (row - 1) else if m >= k.rise then min (k.rows - 1) (row + 1) else row
  in
  (max 0 (min sample_max v), row)

(* The codes of one byte, first played first: 4-bit high nibble first;
   2.6-bit bits 7-5, 4-2, then bits 1-0 as the sign and the high
   magnitude bit of a third code whose low bit is 0 (DOSBox-staging's
   decode_adpcm_3bit, FFmpeg's adpcm_sbpro_3; MAME reads bit 0 as the low
   magnitude bit instead); 2-bit bits 7-6 first. *)
let adpcm_codes format b =
  match format with
  | Adpcm4 -> Some (adpcm4, [| b lsr 4; b land 0xF |])
  | Adpcm26 -> Some (adpcm26, [| b lsr 5; (b lsr 2) land 0x7; (b land 0x3) lsl 1 |])
  | Adpcm2 -> Some (adpcm2, [| b lsr 6; (b lsr 4) land 0x3; (b lsr 2) land 0x3; b land 0x3 |])
  | Pcm8 | Pcm8_signed | Pcm16 | Pcm16_unsigned -> None

(* How a block's units share the DACs: the old commands follow the
   mixer's stereo switch; Bxh and Cxh say it in their mode byte. *)
type channels = By_switch | Mono | Stereo

(* What a command asks of the DSP once its parameter bytes are in. *)
type request =
  | Direct_dac of int     (* 10h: one sample straight to the DAC *)
  | Dma_once of format * int * bool
  (* 14h, 74h-77h, 16h, 17h: a block of this many bytes; whether its
     first byte is an ADPCM reference (75h, 77h, 17h) *)
  | High_speed_once       (* 91h: one block of the 48h length *)
  | Dma_auto of format * bool
  (* 1Ch, 90h, 7Dh, 7Fh, 1Fh: blocks of the 48h length; the ADPCM forms
     start with a reference byte *)
  | Dma_new of { format : format; length : int; auto : bool; channels : channels }
  (* Bxh, Cxh: a block of this many units, once, or auto-init with this
     length as the new 48h length *)
  | Midi_uart             (* 34h, 35h: every later byte is MIDI out, until a reset *)
  | Direct_adc            (* 20h *)
  | Time_constant of int  (* 40h *)
  | Output_rate of int    (* 41h, 42h: samples a second *)
  | Block_size of int     (* 48h *)
  | Silence of int        (* 80h: an IRQ after this many byte times *)
  | Halt of width         (* D0h 8-bit, D5h 16-bit *)
  | Speaker_on            (* D1h *)
  | Speaker_off           (* D3h *)
  | Continue of width     (* D4h 8-bit, D6h 16-bit *)
  | Speaker_status        (* D8h *)
  | Exit_auto of width    (* DAh 8-bit, D9h 16-bit *)
  | Invert of int         (* E0h *)
  | Version               (* E1h *)
  | Copyright             (* E3h *)
  | Test_write of int     (* E4h *)
  | Test_read             (* E8h *)
  | Trigger_irq           (* F2h *)
  | Trigger_irq16         (* F3h *)
  | Undocumented_zero     (* F8h *)
  | Unmodelled            (* swallowed with its parameter bytes *)

(* A command byte and the parameter bytes it still wants, by DOSBox's
   dsp_cmd_len_sb. *)
type decoder =
  | Ready of request
  | Needs_one of (int -> request)
  | Needs_two of (int -> int -> request)
  | Needs_three of (int -> int -> int -> request)

let decode_common b =
  match b with
  | 0x10 -> Needs_one (fun v -> Direct_dac v)
  (* 15h: DOSBox plays it as 14h ("Wari hack"). *)
  | 0x14 | 0x15 -> Needs_two (fun lo hi -> Dma_once (Pcm8, length_of lo hi, false))
  | 0x74 -> Needs_two (fun lo hi -> Dma_once (Adpcm4, length_of lo hi, false))
  | 0x75 -> Needs_two (fun lo hi -> Dma_once (Adpcm4, length_of lo hi, true))
  | 0x76 -> Needs_two (fun lo hi -> Dma_once (Adpcm26, length_of lo hi, false))
  | 0x77 -> Needs_two (fun lo hi -> Dma_once (Adpcm26, length_of lo hi, true))
  | 0x16 -> Needs_two (fun lo hi -> Dma_once (Adpcm2, length_of lo hi, false))
  | 0x17 -> Needs_two (fun lo hi -> Dma_once (Adpcm2, length_of lo hi, true))
  | 0x91 -> Ready High_speed_once
  | 0x1C | 0x90 -> Ready (Dma_auto (Pcm8, false))
  | 0x7D -> Ready (Dma_auto (Adpcm4, true))
  | 0x7F -> Ready (Dma_auto (Adpcm26, true))
  | 0x1F -> Ready (Dma_auto (Adpcm2, true))
  (* 86Box: 34h (poll) and 35h (IRQ) enter UART mode; 36h and 37h, the
     time-stamp forms, do nothing there. *)
  | 0x34 | 0x35 -> Ready Midi_uart
  | 0x20 -> Ready Direct_adc
  | 0x40 -> Needs_one (fun tc -> Time_constant tc)
  | 0x48 -> Needs_two (fun lo hi -> Block_size (length_of lo hi))
  | 0x80 -> Needs_two (fun lo hi -> Silence (length_of lo hi))
  | 0xD0 -> Ready (Halt Bits8)
  | 0xD1 -> Ready Speaker_on
  | 0xD3 -> Ready Speaker_off
  | 0xD4 -> Ready (Continue Bits8)
  | 0xD8 -> Ready Speaker_status
  | 0xDA -> Ready (Exit_auto Bits8)
  | 0xE0 -> Needs_one (fun v -> Invert v)
  | 0xE1 -> Ready Version
  | 0xE4 -> Needs_one (fun v -> Test_write v)
  | 0xE8 -> Ready Test_read
  | 0xF2 -> Ready Trigger_irq
  | 0xF8 -> Ready Undocumented_zero
  | 0x24 | 0x41 | 0x42 -> Needs_two (fun _ _ -> Unmodelled)
  | 0x38 | 0xE2 -> Needs_one (fun _ -> Unmodelled)
  | _ -> Ready Unmodelled

(* Bxh (16-bit) and Cxh (8-bit): bit 2 asks for auto-init. Bit 3 (input)
   and bit 1 (FIFO) change nothing here: DOSBox-staging plays every Bxh
   and Cxh code the same way, and a program recording with one programs
   its DMA channel to write, which moves no data. The mode byte: bit 4
   signed, bit 5 stereo (Creative's Guide, Bxh). *)
let command_group = 0xF0
let new_dma_16 = 0xB0
let new_dma_8 = 0xC0
let new_dma_auto = 0x04
let mode_signed = 0x10
let mode_stereo = 0x20

let new_dma bits code =
  Needs_three
    (fun mode lo hi ->
      let format =
        match bits, mode land mode_signed <> 0 with
        | Bits8, false -> Pcm8
        | Bits8, true -> Pcm8_signed
        | Bits16, true -> Pcm16
        | Bits16, false -> Pcm16_unsigned
      in
      Dma_new
        { format; length = length_of lo hi; auto = code land new_dma_auto <> 0;
          channels = (if mode land mode_stereo <> 0 then Stereo else Mono) })

(* DSP 4.05's own commands. 41h takes the rate high byte first. 42h (the
   input rate) sets the same rate, as in DOSBox-staging, which needs it
   for Fasttracker II. 04h, 05h, 08h, 0Eh, 0Fh and F9h talk to the ASP
   chip, which this card does not have: they swallow their parameter
   bytes (DOSBox-staging dsp_cmd_len_sb16) and answer nothing. *)
let decode_sb16 b =
  match b with
  | 0x41 | 0x42 -> Some (Needs_two (fun hi lo -> Output_rate ((hi lsl 8) lor lo)))
  | 0x04 | 0x08 | 0x0F | 0xF9 -> Some (Needs_one (fun _ -> Unmodelled))
  | 0x05 | 0x0E -> Some (Needs_two (fun _ _ -> Unmodelled))
  | 0xD5 -> Some (Ready (Halt Bits16))
  | 0xD6 -> Some (Ready (Continue Bits16))
  | 0xD9 -> Some (Ready (Exit_auto Bits16))
  | 0xE3 -> Some (Ready Copyright)
  | 0xF3 -> Some (Ready Trigger_irq16)
  | _ when b land command_group = new_dma_16 -> Some (new_dma Bits16 b)
  | _ when b land command_group = new_dma_8 -> Some (new_dma Bits8 b)
  | _ -> None

type model = Sb2 | Sb_pro2 | Sb16

let decode model b =
  match model with
  | Sb16 -> (match decode_sb16 b with Some d -> d | None -> decode_common b)
  | Sb2 | Sb_pro2 -> decode_common b

(* A command still taking parameter bytes: [got] are those it has,
   oldest first. [code] and [got] are what a snapshot keeps; [k] is
   rebuilt from them. *)
type pending =
  | No_command
  | One_left of { code : int; got : int list; k : int -> request }
  | Two_left of { code : int; got : int list; k : int -> int -> request }
  | Three_left of { code : int; k : int -> int -> int -> request }

type reset = Running | Held | Releasing of int  (* AAh at this cycle *)

(* A single block queued behind an auto-init block. *)
type queued = {
  q_format : format;
  q_length : int;
  q_channels : channels;
  q_reference : bool;   (* sound only: its first byte is an ADPCM reference *)
}

type block = {
  left : int;                     (* units still to take in this block *)
  format : format;
  channels : channels;
  auto : bool;                    (* another block follows this one *)
  queued : queued option;         (* a single block waiting behind this one *)
  reference : bool;
  (* sound only: the next byte is an ADPCM reference. The byte's time is
     the same either way, so a snapshot does not carry it. *)
}

(* What the DAC plays from cycle [start]: [values] one after another,
   value k from [start + k * span / n] of [n], the last one holding on. A
   PCM byte, a 10h byte and an ADPCM reference are one value; an ADPCM
   byte is its 2-4 decoded codes over the byte's time. *)
type run = { values : int array; start : int; span : int }

type playback = Idle | Playing of block * int (* next byte at this cycle *) | Paused of block

let model_names = [ ("2", Sb2); ("pro2", Sb_pro2); ("16", Sb16) ]

(* E1h: DSP 2.01 on the SB 2.0, 3.02 on the SB Pro 2, 4.05 on the SB16
   (Creative's Guide, Table 6-1; DOSBox-staging answers 4.05). *)
let version = function Sb2 -> (0x02, 0x01) | Sb_pro2 -> (0x03, 0x02) | Sb16 -> (0x04, 0x05)

(* ---------- CT1345 mixer (SB Pro 2) ---------- *)

let mixer_index_port = 0x224
let mixer_data_port = 0x225

(* The registers of the Creative Hardware Programming Guide's Figure 4-2.
   [mixer_regs] is the order a snapshot writes them in; [mixer_slot] is
   where each is kept. Every use goes through [mixer_slot], so the two
   need not agree. *)
type mixer_reg = Voice | Mic | Input | Output | Master | Fm | Cd | Line

let mixer_regs = [| Voice; Mic; Input; Output; Master; Fm; Cd; Line |]

let mixer_slot = function
  | Voice -> 0 | Mic -> 1 | Input -> 2 | Output -> 3 | Master -> 4 | Fm -> 5 | Cd -> 6 | Line -> 7

let mixer_reg_of_index = function
  | 0x04 -> Some Voice
  | 0x0A -> Some Mic
  | 0x0C -> Some Input
  | 0x0E -> Some Output
  | 0x22 -> Some Master
  | 0x26 -> Some Fm
  | 0x28 -> Some Cd
  | 0x2E -> Some Line
  | _ -> None

(* Any value written to 00h resets the mixer; 00h reads 00h. *)
let mixer_reset_index = 0x00
let mixer_reset_read = 0x00

(* An index with no register reads 0Ah and drops writes (DOSBox
   ctmixer_read's default for an SB Pro). *)
let mixer_unknown_read = 0x0A

(* A stereo volume holds the left step in bits 7-5 and the right in bits
   3-1. 0Eh holds the stereo switch (bit 1) and the output filter's off
   switch (bit 5). The filters are kept and read back; they do not change
   the sound. *)
let volume_bits = 0xEE
let stereo_bit = 0x02
let output_filter_off_bit = 0x20
let output_bits = stereo_bit lor output_filter_off_bit
let mic_bits = 0x06
let all_bits = 0xFF

(* What a register keeps of a write, and the bits that read 1 whatever was
   written, as DOSBox reads them back: bits 4 and 0 of a volume and of
   0Eh; 0Ah the two bits of its level; 0Ch the whole byte. *)
let kept = function
  | Voice | Master | Fm | Cd | Line -> volume_bits
  | Output -> output_bits
  | Mic -> mic_bits
  | Input -> all_bits

let volume_ones = 0x11

let read_ones = function
  | Voice | Master | Fm | Cd | Line | Output -> volume_ones
  | Mic | Input -> 0

(* After a write to 00h, and at power-on: the Guide's defaults (0: mono,
   filters on, microphone input, line and microphone at -46dB), except
   that voice, master, FM and CD start at step 7 (0dB) as DOSBox's
   ctmixer_reset sets them. The Guide's step 4 (-11dB) for voice, master
   and FM would play a game that never sets the mixer 22dB below the SB
   2.0. *)
let reset_value = function
  | Voice | Master | Fm | Cd -> volume_bits
  | Mic | Input | Output | Line -> 0

(* Step n of a volume: -(7 - n) x 11/3 dB for n = 1..7, -46dB for 0 (the
   Guide: 0 to 7 is -46dB to 0dB, step 4 is -11dB), as round(4096 x
   10^(dB/20)). *)
let step_gain_bits = 12
let step_gains = [| 21; 325; 496; 757; 1154; 1761; 2686; 4096 |]
let gain_unity = 1 lsl (2 * step_gain_bits)
let step_mask = 0x7
let left_step v = (v lsr 5) land step_mask
let right_step v = (v lsr 1) land step_mask

type side = Left | Right

let other = function Left -> Right | Right -> Left

(* The side the next stereo unit goes to. [fresh] holds from a reset until
   the DSP takes its first DMA unit. *)
type turn = { mutable next_side : side; mutable fresh : bool }

(* After a reset an SB Pro's stereo stream starts right, an SB16's left
   (DOSBox-staging maybe_silence swaps a frame's samples on an SB Pro
   only). *)
let first_side_pro = Right
let first_side_16 = Left

(* What the SB Pro 2 adds to the SB 2.0: the mixer and the stereo turn. *)
type pro = {
  mutable index : int;            (* 224h *)
  regs : int array;               (* by [mixer_slot], each within [kept] *)
  turn : turn;
}

(* What the SB16 adds as far as this stage goes: the mixer's index and the
   SB Pro's stereo switch (0Eh bit 1), which DOSBox-staging keeps on the
   SB16 for the old commands; the stereo turn; and the second DMA
   controller. This machine has that controller only with an SB16, so
   the card carries it. *)
type sb16 = {
  mutable mixer_index : int;      (* 224h *)
  mutable stereo_switch : bool;
  turn16 : turn;
  dma16 : Dos_dma.word Dos_dma.t;
}

type card = Sb2_dsp | Sb_pro2_dsp of pro | Sb16_dsp of sb16

let reset_mixer p = Array.iter (fun reg -> p.regs.(mixer_slot reg) <- reset_value reg) mixer_regs

let new_pro () =
  let p =
    { index = 0; regs = Array.make (Array.length mixer_regs) 0;
      turn = { next_side = first_side_pro; fresh = true } }
  in
  reset_mixer p;
  p

let new_sb16 () =
  { mixer_index = 0; stereo_switch = false; turn16 = { next_side = first_side_16; fresh = true };
    dma16 = Dos_dma.create_second () }

let stereo p = p.regs.(mixer_slot Output) land stereo_bit <> 0

(* Where a DAC value goes: an SB 2.0, a mono transfer, a 10h byte and
   ADPCM play on both sides. *)
type route = Both | One of side

type t = {
  card : card;
  mutable reset : reset;
  mutable answers : int list;          (* oldest first *)
  mutable last_answer : int;
  mutable pending : pending;
  mutable playback : playback;
  mutable timers : int list;           (* 8-bit IRQ cycles, earliest first *)
  mutable timers16 : int list;         (* 16-bit IRQ cycles (F3h), SB16 only *)
  mutable irq_high : bool;             (* 8-bit IRQ raised, not yet acknowledged through 22Eh *)
  mutable irq16_high : bool;           (* 16-bit IRQ, acknowledged through 22Fh; SB16 only *)
  mutable time_constant : int;
  mutable hertz : int option;
  (* the rate 41h or 42h set, until a 40h or a reset; SB16 only *)
  mutable block_length : int;
  mutable speaker : bool;
  mutable test_register : int;
  mutable uart : bool;                 (* MIDI UART: 22Ch bytes are MIDI out *)
  mutable dac_left : run;              (* what each DAC plays, a signed 16-bit level *)
  mutable dac_right : run;
  mutable reference : int;             (* the ADPCM decoder's sample, 0..255 *)
  mutable row : int;                   (* the ADPCM decoder's step row *)
  mutable before_output : int -> unit;
  (* Told the cycle just before [dac] or [speaker] changes, so a listener
     can turn the time up to it into sound (RFC 0006). *)
}

let rest_run = { values = [| dac_rest |]; start = 0; span = 0 }

let create model =
  let card =
    match model with
    | Sb2 -> Sb2_dsp
    | Sb_pro2 -> Sb_pro2_dsp (new_pro ())
    | Sb16 -> Sb16_dsp (new_sb16 ())
  in
  { card; reset = Running; answers = []; last_answer = ready_byte; pending = No_command;
    playback = Idle; timers = []; timers16 = []; irq_high = false; irq16_high = false;
    time_constant = default_time_constant; hertz = None;
    block_length = default_block; speaker = false; test_register = 0;
    uart = false; dac_left = rest_run; dac_right = rest_run;
    reference = u8_center; row = 0; before_output = ignore }

let model t = match t.card with Sb2_dsp -> Sb2 | Sb_pro2_dsp _ -> Sb_pro2 | Sb16_dsp _ -> Sb16

let dma16 t = match t.card with Sb16_dsp s -> Some s.dma16 | Sb2_dsp | Sb_pro2_dsp _ -> None

(* The card's resources as Creative's install program writes them: port
   220h (the ports above), IRQ 7 (Dos_pic.Sound_blaster), DMA channel 1
   (the pull in [advance]), on the SB16 the 16-bit DMA channel 5, and the
   type: 3 for the SB 2.0, 4 for the SB Pro 2, 6 for the SB16. *)
let blaster = function
  | Sb2 -> "A220 I7 D1 T3"
  | Sb_pro2 -> "A220 I7 D1 T4"
  | Sb16 -> "A220 I7 D1 H5 T6"

(* A source's volume times the master volume, left and right, out of
   [gain_unity]. The SB 2.0 has no mixer; the SB16's volumes come with
   its own stage (RFC 0008, 3b2). *)
let gains t reg =
  match t.card with
  | Sb2_dsp | Sb16_dsp _ -> (gain_unity, gain_unity)
  | Sb_pro2_dsp p ->
    let v = p.regs.(mixer_slot reg) and m = p.regs.(mixer_slot Master) in
    ( step_gains.(left_step v) * step_gains.(left_step m),
      step_gains.(right_step v) * step_gains.(right_step m) )

let dac_gains t = gains t Voice
let fm_gains t = gains t Fm

let on_output t f = t.before_output <- f

(* The value [run] plays at cycle [c] and the cycle the next one begins. *)
let run_at { values; start; span } c =
  let n = Array.length values in
  let begins k = start + (k * span / n) in
  (* the last value begun by [c] *)
  let rec find k = if k + 1 < n && begins (k + 1) <= c then find (k + 1) else k in
  let k = find 0 in
  (values.(k), if k + 1 < n then begins (k + 1) else max_int)

(* D1h and D3h switch the output on the SB Pro and before; on DSP 4.xx
   they only set the flag D8h reads (Creative's Guide, D3h). *)
let speaker_gates t = match t.card with Sb2_dsp | Sb_pro2_dsp _ -> true | Sb16_dsp _ -> false

let output_at t c =
  if speaker_gates t && not t.speaker then (0, 0, max_int)
  else
    let l, next_l = run_at t.dac_left c and r, next_r = run_at t.dac_right c in
    (l, r, min next_l next_r)

let play t ~at ~span route values =
  t.before_output at;
  let run = { values; start = at; span } in
  match route with
  | Both -> t.dac_left <- run; t.dac_right <- run
  | One Left -> t.dac_left <- run
  | One Right -> t.dac_right <- run

let set_dac t ~at route v = play t ~at ~span:0 route [| v |]

(* A unit of the playing block at its own cycle [at], over [span] cycles,
   to [route]: a PCM sample, an ADPCM reference, or ADPCM codes. *)
let take_byte t ~at ~span route format ~reference v =
  match adpcm_codes format v with
  | None -> set_dac t ~at route (pcm_level format v)
  | Some _ when reference ->
    t.reference <- v;
    t.row <- 0;
    set_dac t ~at route (of_u8 v)
  | Some (k, codes) ->
    let values =
      Array.map
        (fun code ->
          let v, row = adpcm_step k ~reference:t.reference ~row:t.row code in
          t.reference <- v;
          t.row <- row;
          of_u8 v)
        codes
    in
    play t ~at ~span route values

let set_speaker t ~at on =
  t.before_output at;
  t.speaker <- on

let sample_us t = 256 - t.time_constant

(* Whether a block's units alternate between the DACs. The old commands
   read the mixer's stereo switch at each unit; ADPCM is always mono. *)
let stereo_block t b =
  match b.format with
  | Adpcm4 | Adpcm26 | Adpcm2 -> false
  | Pcm8 | Pcm8_signed | Pcm16 | Pcm16_unsigned ->
    (match b.channels, t.card with
     | Stereo, _ -> true
     | Mono, _ | By_switch, Sb2_dsp -> false
     | By_switch, Sb_pro2_dsp p -> stereo p
     | By_switch, Sb16_dsp s -> s.stereo_switch)

(* The time of [samples] sample periods: 256 - TC µs each after 40h, one
   second over the rate after 41h or 42h. A rate is any number a program
   writes, so its period takes at least a cycle. *)
let period_cycles t ~hz ~samples =
  match t.hertz with
  | None -> cycles_of_us ~hz (sample_us t * samples)
  | Some rate -> max 1 (samples * hz / rate)

(* How many units share one sample period. The old commands take one
   unit a period, stereo or not: a program doubles the rate for SB Pro
   stereo (Creative's Guide, 40h). Bxh and Cxh take a frame a period, so
   their stereo units take half a period each (the Guide, 41h: "no need
   to pre-multiply the sampling rate by two"). DOSBox-staging counts the
   same way (dsp_prepare_dma_old halves the frame rate for stereo,
   dsp_prepare_dma_new does not). *)
let stereo_units = 2

let unit_cycles t ~hz b =
  let period = period_cycles t ~hz ~samples:(samples_per_unit b.format) in
  match b.channels with
  | Stereo -> max 1 (period / stereo_units)
  | Mono | By_switch -> period

(* DOSBox DspBufSize: a full buffer drops the answer. *)
let answer_capacity = 64

let answer t b =
  if List.length t.answers < answer_capacity then t.answers <- t.answers @ [ b land 0xFF ]
let answer_alone t b = t.answers <- [ b land 0xFF ]

let add_timer t at = t.timers <- List.merge compare [ at ] t.timers

(* DOSBox dsp_reset: the DSP stops and forgets; the test register stays.
   The speaker flag goes off (DOSBox init_speaker_state, SB Pro and
   before; the SB16's output does not follow it). Each DAC keeps the
   value it has now; ADPCM codes still to come in the current byte do not
   play. The next stereo unit goes to the first side again, and the next
   DMA unit is the first since a reset (DOSBox-staging dsp_reset:
   remain_size, first_transfer). The mixer is a chip of its own and keeps
   its registers. *)
let reset_turn turn ~first =
  turn.next_side <- first;
  turn.fresh <- true

let reset_dsp t ~now =
  t.answers <- [];
  t.pending <- No_command;
  t.playback <- Idle;
  t.timers <- [];
  t.timers16 <- [];
  t.irq_high <- false;
  t.irq16_high <- false;
  t.time_constant <- default_time_constant;
  t.hertz <- None;
  t.block_length <- default_block;
  set_speaker t ~at:now false;
  t.before_output now;
  let hold run = { values = [| fst (run_at run now) |]; start = now; span = 0 } in
  t.dac_left <- hold t.dac_left;
  t.dac_right <- hold t.dac_right;
  t.reference <- u8_center;
  t.row <- 0;
  t.uart <- false;
  match t.card with
  | Sb2_dsp -> ()
  | Sb_pro2_dsp p -> reset_turn p.turn ~first:first_side_pro
  | Sb16_dsp s -> reset_turn s.turn16 ~first:first_side_16

(* A new transfer drops an unacknowledged IRQ of either kind (DOSBox
   dsp_do_dma_transfer). *)
let drop_irqs t =
  t.irq_high <- false;
  t.irq16_high <- false

let start_single t ~hz ~now format length ~channels ~reference =
  drop_irqs t;
  let queued =
    Some { q_format = format; q_length = length; q_channels = channels; q_reference = reference }
  in
  match t.playback with
  | Playing (({ auto = true; _ } as b), next) ->
    t.playback <- Playing ({ b with auto = false; queued }, next)
  | Paused ({ auto = true; _ } as b) -> t.playback <- Paused { b with auto = false; queued }
  | Idle | Playing ({ auto = false; _ }, _) | Paused { auto = false; _ } ->
    let b = { left = length; format; channels; auto = false; queued = None; reference } in
    t.playback <- Playing (b, now + unit_cycles t ~hz b)

let start_auto t ~hz ~now format ~channels ~reference =
  drop_irqs t;
  let b = { left = t.block_length; format; channels; auto = true; queued = None; reference } in
  t.playback <- Playing (b, now + unit_cycles t ~hz b)

(* E3h's answer, with its closing NUL (DOSBox-staging dsp_do_command). *)
let copyright = "COPYRIGHT (C) CREATIVE TECHNOLOGY LTD, 1992.\000"

let of_width w b = width b.format = w

let run t ~hz ~now req =
  match req with
  | Direct_dac v -> set_dac t ~at:now Both (of_u8 v)
  | Unmodelled -> ()
  | Dma_once (format, length, reference) ->
    start_single t ~hz ~now format length ~channels:By_switch ~reference
  | High_speed_once ->
    start_single t ~hz ~now Pcm8 t.block_length ~channels:By_switch ~reference:false
  | Dma_auto (format, reference) -> start_auto t ~hz ~now format ~channels:By_switch ~reference
  | Dma_new { format; length; auto = false; channels } ->
    start_single t ~hz ~now format length ~channels ~reference:false
  | Dma_new { format; length; auto = true; channels } ->
    t.block_length <- length;
    start_auto t ~hz ~now format ~channels ~reference:false
  | Midi_uart -> t.uart <- true
  | Direct_adc -> answer t adc_silence
  | Time_constant tc ->
    t.time_constant <- tc;
    t.hertz <- None
  | Output_rate rate -> t.hertz <- Some (max 1 rate)
  | Block_size length -> t.block_length <- length
  | Silence length -> add_timer t (now + (length * period_cycles t ~hz ~samples:1))
  (* D0h, D4h and DAh act on an 8-bit transfer, D5h, D6h and D9h on a
     16-bit one (Creative's Guide); every transfer of an SB 2.0 or Pro 2
     is 8-bit. *)
  | Halt w ->
    (match t.playback with
     | Playing (b, _) when of_width w b -> t.playback <- Paused b
     | Playing _ | Idle | Paused _ -> ())
  | Continue w ->
    (match t.playback with
     | Paused b when of_width w b -> t.playback <- Playing (b, now + unit_cycles t ~hz b)
     | Paused _ | Idle | Playing _ -> ())
  | Speaker_on -> set_speaker t ~at:now true
  | Speaker_off -> set_speaker t ~at:now false
  | Speaker_status -> answer_alone t (if t.speaker then speaker_on_answer else speaker_off_answer)
  | Exit_auto w ->
    (match t.playback with
     | Playing (b, next) when of_width w b -> t.playback <- Playing ({ b with auto = false }, next)
     | Paused b when of_width w b -> t.playback <- Paused { b with auto = false }
     | Playing _ | Paused _ | Idle -> ())
  | Invert v -> answer_alone t (lnot v)
  | Version ->
    let major, minor = version (model t) in
    answer_alone t major;
    answer t minor
  | Copyright ->
    t.answers <- [];
    String.iter (fun c -> answer t (Char.code c)) copyright
  | Test_write v -> t.test_register <- v
  | Test_read -> answer_alone t t.test_register
  | Trigger_irq -> add_timer t (now + cycles_of_us ~hz trigger_delay_us)
  (* DOSBox-staging raises it at once: the next event of the DSP. *)
  | Trigger_irq16 -> t.timers16 <- List.merge compare [ now ] t.timers16
  | Undocumented_zero -> answer_alone t undocumented_answer

(* In UART mode the byte goes to MIDI out, which has no device here. *)
let write t ~hz ~now b =
  if t.uart then ()
  else
  match t.pending with
  | No_command ->
    (match decode (model t) b with
     | Ready req -> run t ~hz ~now req
     | Needs_one k -> t.pending <- One_left { code = b; got = []; k }
     | Needs_two k -> t.pending <- Two_left { code = b; got = []; k }
     | Needs_three k -> t.pending <- Three_left { code = b; k })
  | One_left { k; _ } ->
    t.pending <- No_command;
    run t ~hz ~now (k b)
  | Two_left { code; got; k } -> t.pending <- One_left { code; got = got @ [ b ]; k = k b }
  | Three_left { code; k } -> t.pending <- Two_left { code; got = [ b ]; k = k b }

let reset_write t ~hz ~now v =
  let held = v land 1 <> 0 in
  match t.reset, held with
  | (Running | Releasing _), true -> reset_dsp t ~now; t.reset <- Held
  | Held, false -> t.reset <- Releasing (now + cycles_of_us ~hz reset_delay_us)
  | Held, true | (Running | Releasing _), false -> ()

(* A volume or the stereo switch changes what the DACs and the FM chip
   sound like from [now] on. *)
let mixer_write t p ~now v =
  if p.index = mixer_reset_index then begin
    t.before_output now;
    reset_mixer p
  end
  else
    match mixer_reg_of_index p.index with
    | None -> ()
    | Some reg ->
      t.before_output now;
      p.regs.(mixer_slot reg) <- v land kept reg

let mixer_read p =
  if p.index = mixer_reset_index then mixer_reset_read
  else
    match mixer_reg_of_index p.index with
    | None -> mixer_unknown_read
    | Some reg -> p.regs.(mixer_slot reg) lor read_ones reg

(* ---------- the SB16's mixer, as far as this stage goes ---------- *)

(* 0Eh keeps the stereo switch and reads as the SB Pro's does, with the
   filter on (DOSBox-staging ctmixer_read). 80h and 81h read the card's
   wiring: IRQ 7 (bit 2), DMA 1 (bit 1) and DMA 5 (bit 5). Writes to them
   are dropped: this machine's IRQ line and DMA channels are fixed (RFC
   0008). 82h reads the pending IRQs, bit 0 8-bit and bit 1 16-bit, with
   bit 5 set as DOSBox-staging reads it on an SB16; the MPU-401's (bit 2)
   is not reported. A reset (00h) turns the stereo switch off, as on the
   SB Pro 2. Every other index reads 0Ah and drops writes. *)
let output_index = 0x0E
let irq_select_index = 0x80
let dma_select_index = 0x81
let irq_status_index = 0x82
let irq_select_7 = 0x04
let dma_select_1_5 = 0x22
let irq_status_8 = 0x01
let irq_status_16 = 0x02
let irq_status_sb16 = 0x20

let sb16_mixer_write t s ~now v =
  if s.mixer_index = mixer_reset_index then begin
    t.before_output now;
    s.stereo_switch <- false
  end
  else if s.mixer_index = output_index then begin
    t.before_output now;
    s.stereo_switch <- v land stereo_bit <> 0
  end

let bit_if b v = if b then v else 0

let sb16_mixer_read t s =
  let i = s.mixer_index in
  if i = mixer_reset_index then mixer_reset_read
  else if i = output_index then volume_ones lor bit_if s.stereo_switch stereo_bit
  else if i = irq_select_index then irq_select_7
  else if i = dma_select_index then dma_select_1_5
  else if i = irq_status_index then
    bit_if t.irq_high irq_status_8 lor bit_if t.irq16_high irq_status_16 lor irq_status_sb16
  else mixer_unknown_read

(* 22Fh: a read acknowledges the 16-bit IRQ and reads FFh (DOSBox-staging
   read_sb). *)
let ack16_port = 0x22F
let ack16_read = 0xFF

let port_out t ~hz ~now p v =
  let v = v land 0xFF in
  if p = reset_port then begin reset_write t ~hz ~now v; true end
  else if p = write_port then begin write t ~hz ~now v; true end
  else
    match t.card with
    | Sb_pro2_dsp m when p = mixer_index_port -> m.index <- v; true
    | Sb_pro2_dsp m when p = mixer_data_port -> mixer_write t m ~now v; true
    | Sb16_dsp s when p = mixer_index_port -> s.mixer_index <- v; true
    | Sb16_dsp s when p = mixer_data_port -> sb16_mixer_write t s ~now v; true
    | Sb2_dsp | Sb_pro2_dsp _ | Sb16_dsp _ -> false

let read_data t =
  match t.answers with
  | b :: rest ->
    t.answers <- rest;
    t.last_answer <- b;
    b
  | [] -> t.last_answer

let write_status t =
  match t.reset with
  | Running -> status_clear
  | Held | Releasing _ -> status_in_reset

let read_status t =
  t.irq_high <- false;
  if t.answers = [] then status_clear else status_set

let port_in t p =
  if p = reset_port then Some reset_port_read
  else if p = read_data_port then Some (read_data t)
  else if p = write_port then Some (write_status t)
  else if p = read_status_port then Some (read_status t)
  else
    match t.card with
    | Sb_pro2_dsp m when p = mixer_index_port -> Some m.index
    | Sb_pro2_dsp m when p = mixer_data_port -> Some (mixer_read m)
    | Sb16_dsp s when p = mixer_index_port -> Some s.mixer_index
    | Sb16_dsp s when p = mixer_data_port -> Some (sb16_mixer_read t s)
    | Sb16_dsp _ when p = ack16_port ->
      t.irq16_high <- false;
      Some ack16_read
    | Sb2_dsp | Sb_pro2_dsp _ | Sb16_dsp _ -> None

(* The 8-bit and the 16-bit IRQ share the card's line (Creative's Guide,
   "Sharing of Interrupts"). *)
let irq_line t = t.irq_high || t.irq16_high

let due_at t =
  let reset = match t.reset with Releasing at -> at | Running | Held -> max_int in
  let first = function at :: _ -> at | [] -> max_int in
  let byte = match t.playback with Playing (_, next) -> next | Idle | Paused _ -> max_int in
  min reset (min (min (first t.timers) (first t.timers16)) byte)

(* Where the DMA unit of block [b] goes; [None] drops it. A stereo block
   ([stereo_block]) sends its units to the two sides in turn: right,
   left, ... on an SB Pro 2, left, right, ... on an SB16. The side moves
   on with every such unit, across blocks, and only a reset sends it back
   to the first side (DOSBox-staging: maybe_silence swaps an SB Pro's
   frame, and remain_size carries an odd unit into the next transfer).
   The first DMA unit after a reset is dropped and moves no side when its
   block is one unit long and stereo (DOSBox-staging first_transfer,
   issue 2942). The mixer's switch is read at each unit, so writing 0Eh
   during an old command's block takes effect at its next unit. ADPCM
   plays on both sides, as DOSBox-staging's decode_adpcm_dma does. *)
let route_of t b =
  let taken turn =
    let first = turn.fresh in
    turn.fresh <- false;
    if not (stereo_block t b) then Some Both
    else if first && b.left = 1 then None
    else begin
      let side = turn.next_side in
      turn.next_side <- other side;
      Some (One side)
    end
  in
  match t.card with
  | Sb2_dsp -> Some Both
  | Sb_pro2_dsp p -> taken p.turn
  | Sb16_dsp s -> taken s.turn16

(* What plays after a block: the single block queued behind it, another
   auto-init block, or nothing. *)
let next_block t b =
  match b.queued, b.auto with
  | Some { q_format; q_length; q_channels; q_reference }, _ ->
    Some
      { left = q_length; format = q_format; channels = q_channels; auto = false; queued = None;
        reference = q_reference }
  | None, true -> Some { b with left = t.block_length; reference = false }
  | None, false -> None

(* The pull of one unit of block [b]: 8-bit units from DMA 1, 16-bit ones
   from DMA 5. Only an SB16 decodes Bxh, so no other card has a 16-bit
   block; were it to, the block would wait as on a masked channel. *)
let pull_unit t ~dma ~mem b =
  match width b.format, t.card with
  | Bits8, (Sb2_dsp | Sb_pro2_dsp _ | Sb16_dsp _) -> Dos_dma.pull dma ~mem Dos_dma.Channel1
  | Bits16, Sb16_dsp s -> Dos_dma.pull s.dma16 ~mem Dos_dma.Channel1
  | Bits16, (Sb2_dsp | Sb_pro2_dsp _) -> Dos_dma.Masked

let advance t ~hz ~now ~dma ~mem =
  let fired = ref false in
  (* A raise while the same kind is still pending is lost; the other
     kind's raise asks the PIC again, as DOSBox-staging sb_raise_irq
     does. *)
  let raise_irq = function
    | Bits8 when not t.irq_high ->
      t.irq_high <- true;
      fired := true
    | Bits16 when not t.irq16_high ->
      t.irq16_high <- true;
      fired := true
    | Bits8 | Bits16 -> ()
  in
  (match t.reset with
   | Releasing at when at <= now ->
     t.reset <- Running;
     answer_alone t ready_byte
   | Releasing _ | Running | Held -> ());
  let due, later = List.partition (fun at -> at <= now) t.timers in
  t.timers <- later;
  if due <> [] then raise_irq Bits8;
  let due16, later16 = List.partition (fun at -> at <= now) t.timers16 in
  t.timers16 <- later16;
  if due16 <> [] then raise_irq Bits16;
  let rec take () =
    match t.playback with
    | Playing (b, next) when next <= now ->
      (match pull_unit t ~dma ~mem b with
       | Dos_dma.Masked ->
         (* The DSP holds its request until the channel opens; the next
            byte goes the moment it does, not in a burst for the wait. *)
         t.playback <- Playing (b, now)
       | (Dos_dma.Data _ | Dos_dma.No_data _) as pulled ->
         (* The byte goes to the DAC at its own time: an 8-bit sample at
            once, ADPCM codes one after another over the byte's time. *)
         let span = unit_cycles t ~hz b in
         (match pulled, route_of t b with
          | Dos_dma.Data { value; _ }, Some route ->
            take_byte t ~at:next ~span route b.format ~reference:b.reference value
          | Dos_dma.Data _, None | (Dos_dma.No_data _ | Dos_dma.Masked), _ -> ());
         (* The next byte's time is its own block's byte time. *)
         let left = b.left - 1 in
         if left > 0 then t.playback <- Playing ({ b with left; reference = false }, next + span)
         else begin
           raise_irq (width b.format);
           t.playback <-
             (match next_block t b with
              | Some nb -> Playing (nb, next + unit_cycles t ~hz nb)
              | None -> Idle)
         end;
         take ())
    | Playing _ | Idle | Paused _ -> ()
  in
  take ();
  !fired

module C = Dos_snap_codec

let block_r = C.range 1 0x10000
let cycle = C.count

(* What a record carries. The SB 2.0's and the Pro 2's records keep the
   bytes they had: four formats, two parameters, one IRQ, the time
   constant, and no channels (their blocks all follow the switch). The
   SB16's record is wider (RFC 0008). *)
type layout = Old | Wide

let format_r = function
  | Old -> C.range 0 (old_formats - 1)
  | Wide -> C.range 0 (Array.length formats - 1)

let put_format w layout f = C.put w ~what:"SB format" (format_r layout) (format_index f)
let get_format r layout = formats.(C.get r ~what:"SB format" (format_r layout))

let channels_r = C.range 0 2
let channels_index = function By_switch -> 0 | Mono -> 1 | Stereo -> 2

let channels_of_index = function
  | 0 -> By_switch
  | 1 -> Mono
  | 2 -> Stereo
  | n -> C.fail (Printf.sprintf "SB channels %d" n)

let put_channels w layout c =
  match layout with
  | Old -> ()
  | Wide -> C.put w ~what:"SB channels" channels_r (channels_index c)

let get_channels r layout =
  match layout with
  | Old -> By_switch
  | Wide -> channels_of_index (C.get r ~what:"SB channels" channels_r)

(* Whether a byte is an ADPCM reference is sound, not machine state: a
   restored SB 2.0 block takes its next byte as codes (the Pro 2's and the
   SB16's records add the marks after). *)
let put_block w layout { left; format; channels; auto; queued; reference = _ } =
  C.put w ~what:"SB block left" block_r left;
  put_format w layout format;
  put_channels w layout channels;
  C.put_bool w auto;
  match queued with
  | None -> C.put_bool w false
  | Some { q_format; q_length; q_channels; q_reference = _ } ->
    C.put_bool w true;
    put_format w layout q_format;
    put_channels w layout q_channels;
    C.put w ~what:"SB queued block" block_r q_length

let get_block r layout =
  let left = C.get r ~what:"SB block left" block_r in
  let format = get_format r layout in
  let channels = get_channels r layout in
  let auto = C.get_bool r in
  let queued =
    if C.get_bool r then begin
      let q_format = get_format r layout in
      let q_channels = get_channels r layout in
      Some
        { q_format; q_channels; q_length = C.get r ~what:"SB queued block" block_r;
          q_reference = false }
    end
    else None
  in
  { left; format; channels; auto; queued; reference = false }

let put_list w ~what r l =
  C.put w ~what:(what ^ " count") C.count (List.length l);
  List.iter (C.put w ~what r) l

let get_list r ~what rng =
  let n = C.get r ~what:(what ^ " count") C.count in
  List.init n (fun _ -> C.get r ~what rng)

let reset_tag = C.range 0 2

let pending_tag = function Old -> C.range 0 2 | Wide -> C.range 0 3

(* The old records keep the first parameter of a two-parameter command
   as an option; no SB 2.0 or Pro 2 command takes three. The SB16's record
   keeps the parameters a command has as a list. *)
let put_pending w layout p =
  let tag n = C.put w ~what:"SB pending" (pending_tag layout) n in
  let code c = C.put w ~what:"SB command" C.byte c in
  let got l = put_list w ~what:"SB parameter" C.byte l in
  match layout, p with
  | (Old | Wide), No_command -> tag 0
  | Old, One_left { code = c; got = []; k = _ } ->
    tag 1;
    code c;
    C.put_bool w false
  | Old, One_left { code = c; got = [ f ]; k = _ } ->
    tag 1;
    code c;
    C.put_bool w true;
    C.put w ~what:"SB first parameter" C.byte f
  | Old, Two_left { code = c; got = []; k = _ } -> tag 2; code c
  | Old, (One_left { got = _ :: _ :: _; _ } | Two_left { got = _ :: _; _ } | Three_left _) ->
    invalid_arg "Dos_sb: only an SB16 command takes three parameters"
  | Wide, One_left { code = c; got = l; k = _ } -> tag 1; code c; got l
  | Wide, Two_left { code = c; got = l; k = _ } -> tag 2; code c; got l
  | Wide, Three_left { code = c; k = _ } -> tag 3; code c

(* The decoder is rebuilt from the command byte and the parameters it
   had; a byte that does not take the parameters the snapshot says it
   took is a bad snapshot. *)
let rebuild model ~left code got =
  let bad () = C.fail "SB pending command does not match its parameters" in
  match left, decode model code, got with
  | 1, Needs_one k, [] -> One_left { code; got; k }
  | 1, Needs_two k, [ a ] -> One_left { code; got; k = k a }
  | 1, Needs_three k, [ a; b ] -> One_left { code; got; k = k a b }
  | 2, Needs_two k, [] -> Two_left { code; got; k }
  | 2, Needs_three k, [ a ] -> Two_left { code; got; k = k a }
  | 3, Needs_three k, [] -> Three_left { code; k }
  | _, (Ready _ | Needs_one _ | Needs_two _ | Needs_three _), _ -> bad ()

let get_pending r layout model =
  let tag = C.get r ~what:"SB pending" (pending_tag layout) in
  if tag = 0 then No_command
  else
    let code = C.get r ~what:"SB command" C.byte in
    (* What [put_pending] wrote after the command byte, tag by tag. *)
    let got =
      match layout, tag with
      | Old, 1 -> if C.get_bool r then [ C.get r ~what:"SB first parameter" C.byte ] else []
      | Old, 2 -> []
      | Wide, (1 | 2) -> get_list r ~what:"SB parameter" C.byte
      | Wide, 3 -> []
      | (Old | Wide), n -> C.fail (Printf.sprintf "SB pending tag %d" n)
    in
    rebuild model ~left:tag code got

let playback_tag = C.range 0 2

(* ---------- the records of the SB Pro 2 and the SB16 (RFC 0008) ---------- *)

let side_r = C.range 0 1
let side_index = function Right -> 0 | Left -> 1

let side_of_index = function
  | 0 -> Right
  | 1 -> Left
  | n -> C.fail (Printf.sprintf "SB stereo side %d" n)

let row_r = C.range 0 (List.fold_left (fun m k -> max m (k.rows - 1)) 0 [ adpcm4; adpcm26; adpcm2 ])

(* The stereo turn, the first-unit mark, and the ADPCM decoder with the
   reference marks of the playing and the queued block. The decoder runs
   whether or not sound is on, so these bytes are the same either way. *)
let put_turn_decoder w turn ~reference ~row playback =
  C.put_u8 w ~what:"SB stereo side" side_r (side_index turn.next_side);
  C.put_bool w turn.fresh;
  C.put_u8 w ~what:"SB ADPCM reference" C.byte reference;
  C.put_u8 w ~what:"SB ADPCM row" row_r row;
  match playback with
  | Idle -> ()
  | Playing (b, _) | Paused b ->
    C.put_bool w b.reference;
    Option.iter (fun q -> C.put_bool w q.q_reference) b.queued

let read_turn_decoder r t turn =
  turn.next_side <- side_of_index (C.get_u8 r ~what:"SB stereo side" side_r);
  turn.fresh <- C.get_bool r;
  t.reference <- C.get_u8 r ~what:"SB ADPCM reference" C.byte;
  t.row <- C.get_u8 r ~what:"SB ADPCM row" row_r;
  let marked b =
    let reference = C.get_bool r in
    let queued = Option.map (fun q -> { q with q_reference = C.get_bool r }) b.queued in
    { b with reference; queued }
  in
  t.playback <-
    (match t.playback with
     | Idle -> Idle
     | Playing (b, next) -> Playing (marked b, next)
     | Paused b -> Paused (marked b))

(* After the SB 2.0 record: the mixer, then the turn and the decoder. *)
let put_pro w { index; regs; turn } ~reference ~row playback =
  C.put_u8 w ~what:"SB mixer index" C.byte index;
  Array.iter (fun reg -> C.put_u8 w ~what:"SB mixer register" C.byte regs.(mixer_slot reg)) mixer_regs;
  put_turn_decoder w turn ~reference ~row playback

let read_pro r t p =
  p.index <- C.get_u8 r ~what:"SB mixer index" C.byte;
  Array.iter
    (fun reg ->
      let v = C.get_u8 r ~what:"SB mixer register" C.byte in
      if v land lnot (kept reg) <> 0 then C.fail "SB mixer register holds bits it does not keep";
      p.regs.(mixer_slot reg) <- v)
    mixer_regs;
  read_turn_decoder r t p.turn

(* At the end of the SB16's record: its mixer, the turn and the decoder,
   then the second DMA controller. *)
let put_sb16 w { mixer_index; stereo_switch; turn16; dma16 } ~reference ~row playback =
  C.put_u8 w ~what:"SB mixer index" C.byte mixer_index;
  C.put_bool w stereo_switch;
  put_turn_decoder w turn16 ~reference ~row playback;
  Dos_dma.write_state w dma16

let read_sb16 r t s =
  s.mixer_index <- C.get_u8 r ~what:"SB mixer index" C.byte;
  s.stereo_switch <- C.get_bool r;
  read_turn_decoder r t s.turn16;
  Dos_dma.read_state r s.dma16

let rate_r = C.range 1 0xFFFF

let layout_of = function Sb2_dsp | Sb_pro2_dsp _ -> Old | Sb16_dsp _ -> Wide

(* The full pattern fails the build when a field is added, until the
   snapshot carries it. The SB16's fields (the 16-bit IRQ and its timers,
   the rate in Hz) stay at their power-on values on the other cards, whose
   records leave them out. *)
let write_state w
    { card; reset; answers; last_answer; pending; playback; timers; timers16; irq_high; irq16_high;
      time_constant; hertz; block_length; speaker; test_register; uart;
      dac_left = _; dac_right = _
      (* sound, not machine state: a restored DSP starts at rest *);
      reference; row
      (* the SB Pro 2's and the SB16's records carry the ADPCM decoder;
         the SB 2.0's keeps its bytes, and its restored decoder starts at
         80h in the first row *);
      before_output = _ } =
  let layout = layout_of card in
  let wide f = match layout with Old -> () | Wide -> f () in
  (match reset with
   | Running -> C.put w ~what:"SB reset" reset_tag 0
   | Held -> C.put w ~what:"SB reset" reset_tag 1
   | Releasing at -> C.put w ~what:"SB reset" reset_tag 2; C.put w ~what:"SB reset at" cycle at);
  put_list w ~what:"SB answer" C.byte answers;
  C.put w ~what:"SB last answer" C.byte last_answer;
  put_pending w layout pending;
  (match playback with
   | Idle -> C.put w ~what:"SB playback" playback_tag 0
   | Playing (b, next) ->
     C.put w ~what:"SB playback" playback_tag 1;
     put_block w layout b;
     C.put w ~what:"SB next byte" cycle next
   | Paused b -> C.put w ~what:"SB playback" playback_tag 2; put_block w layout b);
  put_list w ~what:"SB timer" cycle timers;
  wide (fun () -> put_list w ~what:"SB 16-bit timer" cycle timers16);
  C.put_bool w irq_high;
  wide (fun () -> C.put_bool w irq16_high);
  C.put w ~what:"SB time constant" C.byte time_constant;
  wide (fun () ->
      match hertz with
      | None -> C.put_bool w false
      | Some rate -> C.put_bool w true; C.put w ~what:"SB rate" rate_r rate);
  C.put w ~what:"SB block length" block_r block_length;
  C.put_bool w speaker;
  C.put w ~what:"SB test register" C.byte test_register;
  C.put_bool w uart;
  match card with
  | Sb2_dsp -> ()
  | Sb_pro2_dsp p -> put_pro w p ~reference ~row playback
  | Sb16_dsp s -> put_sb16 w s ~reference ~row playback

let read_state r t =
  let layout = layout_of t.card in
  let wide f default = match layout with Old -> default | Wide -> f () in
  t.reset <-
    (match C.get r ~what:"SB reset" reset_tag with
     | 0 -> Running
     | 1 -> Held
     | _ -> Releasing (C.get r ~what:"SB reset at" cycle));
  t.answers <- get_list r ~what:"SB answer" C.byte;
  t.last_answer <- C.get r ~what:"SB last answer" C.byte;
  t.pending <- get_pending r layout (model t);
  t.playback <-
    (match C.get r ~what:"SB playback" playback_tag with
     | 0 -> Idle
     | 1 ->
       let b = get_block r layout in
       Playing (b, C.get r ~what:"SB next byte" cycle)
     | _ -> Paused (get_block r layout));
  t.timers <- get_list r ~what:"SB timer" cycle;
  t.timers16 <- wide (fun () -> get_list r ~what:"SB 16-bit timer" cycle) [];
  t.irq_high <- C.get_bool r;
  t.irq16_high <- wide (fun () -> C.get_bool r) false;
  t.time_constant <- C.get r ~what:"SB time constant" C.byte;
  t.hertz <-
    wide (fun () -> if C.get_bool r then Some (C.get r ~what:"SB rate" rate_r) else None) None;
  t.block_length <- C.get r ~what:"SB block length" block_r;
  t.speaker <- C.get_bool r;
  t.test_register <- C.get r ~what:"SB test register" C.byte;
  t.uart <- C.get_bool r;
  match t.card with
  | Sb2_dsp -> ()
  | Sb_pro2_dsp p -> read_pro r t p
  | Sb16_dsp s -> read_sb16 r t s
