(* A Sound Blaster 2.0 or Pro 2 DSP, and the Pro 2's CT1345 mixer, as a
   DOS game probes and drives them. See dos_sb.mli. *)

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

let length_of lo hi = 1 + lo + (hi lsl 8)

(* What one DMA byte holds: one 8-bit sample, or the ADPCM codes of 2, 3
   or 4 samples. DOSBox takes ADPCM bytes at the sample rate over that
   many (dma.mul); the reference byte of 75h, 77h, 17h and the auto-init
   forms is the block's first byte and takes its turn like the rest. *)
type format = Pcm8 | Adpcm4 | Adpcm26 | Adpcm2

let formats = [| Pcm8; Adpcm4; Adpcm26; Adpcm2 |]
let format_index = function Pcm8 -> 0 | Adpcm4 -> 1 | Adpcm26 -> 2 | Adpcm2 -> 3
let samples_per_byte = function Pcm8 -> 1 | Adpcm4 -> 2 | Adpcm26 -> 3 | Adpcm2 -> 4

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
  | Pcm8 -> None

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
  | Midi_uart             (* 34h, 35h: every later byte is MIDI out, until a reset *)
  | Direct_adc            (* 20h *)
  | Time_constant of int  (* 40h *)
  | Block_size of int     (* 48h *)
  | Silence of int        (* 80h: an IRQ after this many byte times *)
  | Halt                  (* D0h *)
  | Speaker_on            (* D1h *)
  | Speaker_off           (* D3h *)
  | Continue              (* D4h *)
  | Speaker_status        (* D8h *)
  | Exit_auto             (* DAh *)
  | Invert of int         (* E0h *)
  | Version               (* E1h *)
  | Test_write of int     (* E4h *)
  | Test_read             (* E8h *)
  | Trigger_irq           (* F2h *)
  | Undocumented_zero     (* F8h *)
  | Unmodelled            (* swallowed with its parameter bytes *)

(* A command byte and the parameter bytes it still wants, by DOSBox's
   dsp_cmd_len_sb. *)
type decoder =
  | Ready of request
  | Needs_one of (int -> request)
  | Needs_two of (int -> int -> request)

let decode b =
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
  | 0xD0 -> Ready Halt
  | 0xD1 -> Ready Speaker_on
  | 0xD3 -> Ready Speaker_off
  | 0xD4 -> Ready Continue
  | 0xD8 -> Ready Speaker_status
  | 0xDA -> Ready Exit_auto
  | 0xE0 -> Needs_one (fun v -> Invert v)
  | 0xE1 -> Ready Version
  | 0xE4 -> Needs_one (fun v -> Test_write v)
  | 0xE8 -> Ready Test_read
  | 0xF2 -> Ready Trigger_irq
  | 0xF8 -> Ready Undocumented_zero
  | 0x24 | 0x41 | 0x42 -> Needs_two (fun _ _ -> Unmodelled)
  | 0x38 | 0xE2 -> Needs_one (fun _ -> Unmodelled)
  | _ -> Ready Unmodelled

(* A command still taking parameter bytes. [code] and [first] are what a
   snapshot keeps; [k] is rebuilt from them. *)
type pending =
  | No_command
  | One_left of { code : int; first : int option; k : int -> request }
  | Two_left of { code : int; k : int -> int -> request }

type reset = Running | Held | Releasing of int  (* AAh at this cycle *)

(* A single block queued behind an auto-init block. *)
type queued = {
  q_format : format;
  q_length : int;
  q_reference : bool;   (* sound only: its first byte is an ADPCM reference *)
}

type block = {
  left : int;                     (* bytes still to take in this block *)
  format : format;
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

type model = Sb2 | Sb_pro2

let model_names = [ ("2", Sb2); ("pro2", Sb_pro2) ]

(* E1h: DSP 2.01 on the SB 2.0, 3.02 on the SB Pro 2 (Creative's Guide,
   Table 6-1). *)
let version = function Sb2 -> (0x02, 0x01) | Sb_pro2 -> (0x03, 0x02)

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

(* What the SB Pro 2 adds to the SB 2.0: the mixer, and the side the next
   stereo byte goes to. [fresh] holds from a reset until the DSP takes its
   first DMA byte. *)
type pro = {
  mutable index : int;            (* 224h *)
  regs : int array;               (* by [mixer_slot], each within [kept] *)
  mutable next_side : side;
  mutable fresh : bool;
}

type card = Sb2_dsp | Sb_pro2_dsp of pro

let reset_mixer p = Array.iter (fun reg -> p.regs.(mixer_slot reg) <- reset_value reg) mixer_regs

let new_pro () =
  let p = { index = 0; regs = Array.make (Array.length mixer_regs) 0; next_side = Right; fresh = true } in
  reset_mixer p;
  p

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
  mutable timers : int list;           (* IRQ cycles, earliest first *)
  mutable irq_high : bool;             (* raised, not yet acknowledged through 22Eh *)
  mutable time_constant : int;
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
  let card = match model with Sb2 -> Sb2_dsp | Sb_pro2 -> Sb_pro2_dsp (new_pro ()) in
  { card; reset = Running; answers = []; last_answer = ready_byte; pending = No_command;
    playback = Idle; timers = []; irq_high = false; time_constant = default_time_constant;
    block_length = default_block; speaker = false; test_register = 0;
    uart = false; dac_left = rest_run; dac_right = rest_run;
    reference = u8_center; row = 0; before_output = ignore }

let model t = match t.card with Sb2_dsp -> Sb2 | Sb_pro2_dsp _ -> Sb_pro2

(* The card's resources as Creative's install program writes them: port
   220h (the ports above), IRQ 7 (Dos_pic.Sound_blaster), DMA channel 1
   (the pull in [advance]), type 3 for the SB 2.0, 4 for the SB Pro 2. *)
let blaster = function Sb2 -> "A220 I7 D1 T3" | Sb_pro2 -> "A220 I7 D1 T4"

(* A source's volume times the master volume, left and right, out of
   [gain_unity]. The SB 2.0 has no mixer. *)
let gains t reg =
  match t.card with
  | Sb2_dsp -> (gain_unity, gain_unity)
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

let output_at t c =
  if not t.speaker then (0, 0, max_int)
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

(* A byte of the playing block at its own cycle [at], over [span] cycles,
   to [route]: an 8-bit sample, an ADPCM reference, or ADPCM codes. *)
let take_byte t ~at ~span route format ~reference v =
  match adpcm_codes format v with
  | None -> set_dac t ~at route (of_u8 v)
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
let byte_cycles t ~hz format = cycles_of_us ~hz (sample_us t * samples_per_byte format)

(* DOSBox DspBufSize: a full buffer drops the answer. *)
let answer_capacity = 64

let answer t b =
  if List.length t.answers < answer_capacity then t.answers <- t.answers @ [ b land 0xFF ]
let answer_alone t b = t.answers <- [ b land 0xFF ]

let add_timer t at = t.timers <- List.merge compare [ at ] t.timers

(* DOSBox dsp_reset: the DSP stops and forgets; the test register stays.
   The speaker goes off (DOSBox init_speaker_state, SB Pro and before).
   Each DAC keeps the value it has now; ADPCM codes still to come in the
   current byte do not play. The next stereo byte goes right again, and
   the next DMA byte is the first since a reset (DOSBox-staging dsp_reset:
   remain_size, first_transfer). The mixer is a chip of its own and keeps
   its registers. *)
let reset_dsp t ~now =
  t.answers <- [];
  t.pending <- No_command;
  t.playback <- Idle;
  t.timers <- [];
  t.irq_high <- false;
  t.time_constant <- default_time_constant;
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
  | Sb_pro2_dsp p ->
    p.next_side <- Right;
    p.fresh <- true

(* A new transfer drops an unacknowledged IRQ (DOSBox dsp_do_dma_transfer). *)
let start_single t ~hz ~now format length ~reference =
  t.irq_high <- false;
  let queued = Some { q_format = format; q_length = length; q_reference = reference } in
  match t.playback with
  | Playing (({ auto = true; _ } as b), next) ->
    t.playback <- Playing ({ b with auto = false; queued }, next)
  | Paused ({ auto = true; _ } as b) -> t.playback <- Paused { b with auto = false; queued }
  | Idle | Playing ({ auto = false; _ }, _) | Paused { auto = false; _ } ->
    t.playback <-
      Playing
        ( { left = length; format; auto = false; queued = None; reference },
          now + byte_cycles t ~hz format )

let start_auto t ~hz ~now format ~reference =
  t.irq_high <- false;
  t.playback <-
    Playing
      ( { left = t.block_length; format; auto = true; queued = None; reference },
        now + byte_cycles t ~hz format )

let run t ~hz ~now req =
  match req with
  | Direct_dac v -> set_dac t ~at:now Both (of_u8 v)
  | Unmodelled -> ()
  | Dma_once (format, length, reference) -> start_single t ~hz ~now format length ~reference
  | High_speed_once -> start_single t ~hz ~now Pcm8 t.block_length ~reference:false
  | Dma_auto (format, reference) -> start_auto t ~hz ~now format ~reference
  | Midi_uart -> t.uart <- true
  | Direct_adc -> answer t adc_silence
  | Time_constant tc -> t.time_constant <- tc
  | Block_size length -> t.block_length <- length
  | Silence length -> add_timer t (now + (length * byte_cycles t ~hz Pcm8))
  | Halt ->
    (match t.playback with
     | Playing (b, _) -> t.playback <- Paused b
     | Idle | Paused _ -> ())
  | Continue ->
    (match t.playback with
     | Paused b -> t.playback <- Playing (b, now + byte_cycles t ~hz b.format)
     | Idle | Playing _ -> ())
  | Speaker_on -> set_speaker t ~at:now true
  | Speaker_off -> set_speaker t ~at:now false
  | Speaker_status -> answer_alone t (if t.speaker then speaker_on_answer else speaker_off_answer)
  | Exit_auto ->
    (match t.playback with
     | Playing (b, next) -> t.playback <- Playing ({ b with auto = false }, next)
     | Paused b -> t.playback <- Paused { b with auto = false }
     | Idle -> ())
  | Invert v -> answer_alone t (lnot v)
  | Version ->
    let major, minor = version (model t) in
    answer_alone t major;
    answer t minor
  | Test_write v -> t.test_register <- v
  | Test_read -> answer_alone t t.test_register
  | Trigger_irq -> add_timer t (now + cycles_of_us ~hz trigger_delay_us)
  | Undocumented_zero -> answer_alone t undocumented_answer

(* In UART mode the byte goes to MIDI out, which has no device here. *)
let write t ~hz ~now b =
  if t.uart then ()
  else
  match t.pending with
  | No_command ->
    (match decode b with
     | Ready req -> run t ~hz ~now req
     | Needs_one k -> t.pending <- One_left { code = b; first = None; k }
     | Needs_two k -> t.pending <- Two_left { code = b; k })
  | One_left { k; _ } ->
    t.pending <- No_command;
    run t ~hz ~now (k b)
  | Two_left { code; k } -> t.pending <- One_left { code; first = Some b; k = k b }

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

let port_out t ~hz ~now p v =
  let v = v land 0xFF in
  if p = reset_port then begin reset_write t ~hz ~now v; true end
  else if p = write_port then begin write t ~hz ~now v; true end
  else
    match t.card with
    | Sb_pro2_dsp m when p = mixer_index_port -> m.index <- v; true
    | Sb_pro2_dsp m when p = mixer_data_port -> mixer_write t m ~now v; true
    | Sb2_dsp | Sb_pro2_dsp _ -> false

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
    | Sb2_dsp | Sb_pro2_dsp _ -> None

let irq_line t = t.irq_high

let due_at t =
  let reset = match t.reset with Releasing at -> at | Running | Held -> max_int in
  let timer = match t.timers with at :: _ -> at | [] -> max_int in
  let byte = match t.playback with Playing (_, next) -> next | Idle | Paused _ -> max_int in
  min reset (min timer byte)

(* Where the DMA byte of block [b] goes; [None] drops it. On an SB Pro 2
   with the stereo switch on, 8-bit samples go right, left, right, ...: the
   side moves on with every such byte, across blocks, and only a reset
   sends it back to the right (DOSBox-staging: a frame's first byte is its
   right sample, and remain_size carries an odd byte into the next
   transfer). The first DMA byte after a reset is dropped and moves no
   side when its block is one byte long and the switch is on
   (DOSBox-staging first_transfer, issue 2942). The switch is read at each
   byte, so writing 0Eh during a block takes effect at its next byte.
   ADPCM plays on both sides, as DOSBox-staging's decode_adpcm_dma does. *)
let route_of t b =
  match t.card with
  | Sb2_dsp -> Some Both
  | Sb_pro2_dsp p ->
    let first = p.fresh in
    p.fresh <- false;
    (match b.format with
     | Adpcm4 | Adpcm26 | Adpcm2 -> Some Both
     | Pcm8 when not (stereo p) -> Some Both
     | Pcm8 when first && b.left = 1 -> None
     | Pcm8 ->
       let side = p.next_side in
       p.next_side <- other side;
       Some (One side))

(* What plays after a block: the single block queued behind it, another
   auto-init block, or nothing. *)
let next_block t b =
  match b.queued, b.auto with
  | Some { q_format; q_length; q_reference }, _ ->
    Some
      { left = q_length; format = q_format; auto = false; queued = None; reference = q_reference }
  | None, true -> Some { b with left = t.block_length; reference = false }
  | None, false -> None

let advance t ~hz ~now ~dma ~mem =
  let fired = ref false in
  let raise_irq () =
    if not t.irq_high then begin
      t.irq_high <- true;
      fired := true
    end
  in
  (match t.reset with
   | Releasing at when at <= now ->
     t.reset <- Running;
     answer_alone t ready_byte
   | Releasing _ | Running | Held -> ());
  let due, later = List.partition (fun at -> at <= now) t.timers in
  t.timers <- later;
  if due <> [] then raise_irq ();
  let rec take () =
    match t.playback with
    | Playing (b, next) when next <= now ->
      (match Dos_dma.pull dma ~mem Dos_dma.Channel1 with
       | Dos_dma.Masked ->
         (* The DSP holds its request until the channel opens; the next
            byte goes the moment it does, not in a burst for the wait. *)
         t.playback <- Playing (b, now)
       | (Dos_dma.Data _ | Dos_dma.No_data _) as pulled ->
         (* The byte goes to the DAC at its own time: an 8-bit sample at
            once, ADPCM codes one after another over the byte's time. *)
         let span = byte_cycles t ~hz b.format in
         (match pulled, route_of t b with
          | Dos_dma.Data { value; _ }, Some route ->
            take_byte t ~at:next ~span route b.format ~reference:b.reference value
          | Dos_dma.Data _, None | (Dos_dma.No_data _ | Dos_dma.Masked), _ -> ());
         (* The next byte's time is its own block's byte time. *)
         let left = b.left - 1 in
         if left > 0 then t.playback <- Playing ({ b with left; reference = false }, next + span)
         else begin
           raise_irq ();
           t.playback <-
             (match next_block t b with
              | Some nb -> Playing (nb, next + byte_cycles t ~hz nb.format)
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

let format_r = C.range 0 (Array.length formats - 1)
let put_format w f = C.put w ~what:"SB format" format_r (format_index f)
let get_format r = formats.(C.get r ~what:"SB format" format_r)

(* Whether a byte is an ADPCM reference is sound, not machine state: a
   restored block takes its next byte as codes. *)
let put_block w { left; format; auto; queued; reference = _ } =
  C.put w ~what:"SB block left" block_r left;
  put_format w format;
  C.put_bool w auto;
  match queued with
  | None -> C.put_bool w false
  | Some { q_format; q_length; q_reference = _ } ->
    C.put_bool w true;
    put_format w q_format;
    C.put w ~what:"SB queued block" block_r q_length

let get_block r =
  let left = C.get r ~what:"SB block left" block_r in
  let format = get_format r in
  let auto = C.get_bool r in
  let queued =
    if C.get_bool r then begin
      let q_format = get_format r in
      Some { q_format; q_length = C.get r ~what:"SB queued block" block_r; q_reference = false }
    end
    else None
  in
  { left; format; auto; queued; reference = false }

let put_list w ~what r l =
  C.put w ~what:(what ^ " count") C.count (List.length l);
  List.iter (C.put w ~what r) l

let get_list r ~what rng =
  let n = C.get r ~what:(what ^ " count") C.count in
  List.init n (fun _ -> C.get r ~what rng)

let reset_tag = C.range 0 2
let pending_tag = C.range 0 2

let put_pending w p =
  let tag n = C.put w ~what:"SB pending" pending_tag n in
  let code c = C.put w ~what:"SB command" C.byte c in
  match p with
  | No_command -> tag 0
  | One_left { code = c; first; k = _ } ->
    tag 1;
    code c;
    (match first with
     | None -> C.put_bool w false
     | Some f -> C.put_bool w true; C.put w ~what:"SB first parameter" C.byte f)
  | Two_left { code = c; k = _ } -> tag 2; code c

(* The decoder is rebuilt from the command byte; a byte that does not take
   the parameters the snapshot says it took is a bad snapshot. *)
let get_pending r =
  let bad () = C.fail "SB pending command does not match its parameters" in
  match C.get r ~what:"SB pending" pending_tag with
  | 0 -> No_command
  | 1 ->
    let code = C.get r ~what:"SB command" C.byte in
    let first = if C.get_bool r then Some (C.get r ~what:"SB first parameter" C.byte) else None in
    (match decode code, first with
     | Needs_one k, None -> One_left { code; first; k }
     | Needs_two k, Some f -> One_left { code; first; k = k f }
     | (Ready _ | Needs_two _), None | (Ready _ | Needs_one _), Some _ -> bad ())
  | _ ->
    let code = C.get r ~what:"SB command" C.byte in
    (match decode code with
     | Needs_two k -> Two_left { code; k }
     | Ready _ | Needs_one _ -> bad ())
let playback_tag = C.range 0 2

(* ---------- the SB Pro 2's record (RFC 0008) ---------- *)

let side_r = C.range 0 1
let side_index = function Right -> 0 | Left -> 1

let side_of_index = function
  | 0 -> Right
  | 1 -> Left
  | n -> C.fail (Printf.sprintf "SB stereo side %d" n)

let row_r = C.range 0 (List.fold_left (fun m k -> max m (k.rows - 1)) 0 [ adpcm4; adpcm26; adpcm2 ])

(* After the SB 2.0 record: the mixer, the stereo side, the first-byte
   mark, and the ADPCM decoder with the reference marks of the playing
   and the queued block. The decoder runs whether or not sound is on, so
   these bytes are the same either way. *)
let put_pro w { index; regs; next_side; fresh } ~reference ~row playback =
  C.put_u8 w ~what:"SB mixer index" C.byte index;
  Array.iter (fun reg -> C.put_u8 w ~what:"SB mixer register" C.byte regs.(mixer_slot reg)) mixer_regs;
  C.put_u8 w ~what:"SB stereo side" side_r (side_index next_side);
  C.put_bool w fresh;
  C.put_u8 w ~what:"SB ADPCM reference" C.byte reference;
  C.put_u8 w ~what:"SB ADPCM row" row_r row;
  match playback with
  | Idle -> ()
  | Playing (b, _) | Paused b ->
    C.put_bool w b.reference;
    Option.iter (fun q -> C.put_bool w q.q_reference) b.queued

let read_pro r t p =
  p.index <- C.get_u8 r ~what:"SB mixer index" C.byte;
  Array.iter
    (fun reg ->
      let v = C.get_u8 r ~what:"SB mixer register" C.byte in
      if v land lnot (kept reg) <> 0 then C.fail "SB mixer register holds bits it does not keep";
      p.regs.(mixer_slot reg) <- v)
    mixer_regs;
  p.next_side <- side_of_index (C.get_u8 r ~what:"SB stereo side" side_r);
  p.fresh <- C.get_bool r;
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

(* The full pattern fails the build when a field is added, until the
   snapshot carries it. *)
let write_state w
    { card; reset; answers; last_answer; pending; playback; timers; irq_high; time_constant;
      block_length; speaker; test_register; uart;
      dac_left = _; dac_right = _
      (* sound, not machine state: a restored DSP starts at rest *);
      reference; row
      (* the SB Pro 2's record carries the ADPCM decoder; the SB 2.0's
         keeps its bytes, and its restored decoder starts at 80h in the
         first row *);
      before_output = _ } =
  (match reset with
   | Running -> C.put w ~what:"SB reset" reset_tag 0
   | Held -> C.put w ~what:"SB reset" reset_tag 1
   | Releasing at -> C.put w ~what:"SB reset" reset_tag 2; C.put w ~what:"SB reset at" cycle at);
  put_list w ~what:"SB answer" C.byte answers;
  C.put w ~what:"SB last answer" C.byte last_answer;
  put_pending w pending;
  (match playback with
   | Idle -> C.put w ~what:"SB playback" playback_tag 0
   | Playing (b, next) ->
     C.put w ~what:"SB playback" playback_tag 1;
     put_block w b;
     C.put w ~what:"SB next byte" cycle next
   | Paused b -> C.put w ~what:"SB playback" playback_tag 2; put_block w b);
  put_list w ~what:"SB timer" cycle timers;
  C.put_bool w irq_high;
  C.put w ~what:"SB time constant" C.byte time_constant;
  C.put w ~what:"SB block length" block_r block_length;
  C.put_bool w speaker;
  C.put w ~what:"SB test register" C.byte test_register;
  C.put_bool w uart;
  match card with
  | Sb2_dsp -> ()
  | Sb_pro2_dsp p -> put_pro w p ~reference ~row playback

let read_state r t =
  t.reset <-
    (match C.get r ~what:"SB reset" reset_tag with
     | 0 -> Running
     | 1 -> Held
     | _ -> Releasing (C.get r ~what:"SB reset at" cycle));
  t.answers <- get_list r ~what:"SB answer" C.byte;
  t.last_answer <- C.get r ~what:"SB last answer" C.byte;
  t.pending <- get_pending r;
  t.playback <-
    (match C.get r ~what:"SB playback" playback_tag with
     | 0 -> Idle
     | 1 ->
       let b = get_block r in
       Playing (b, C.get r ~what:"SB next byte" cycle)
     | _ -> Paused (get_block r));
  t.timers <- get_list r ~what:"SB timer" cycle;
  t.irq_high <- C.get_bool r;
  t.time_constant <- C.get r ~what:"SB time constant" C.byte;
  t.block_length <- C.get r ~what:"SB block length" block_r;
  t.speaker <- C.get_bool r;
  t.test_register <- C.get r ~what:"SB test register" C.byte;
  t.uart <- C.get_bool r;
  match t.card with
  | Sb2_dsp -> ()
  | Sb_pro2_dsp p -> read_pro r t p
