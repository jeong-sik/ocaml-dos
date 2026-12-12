(* The SB Pro 2's CT1345 mixer and the SB16's CT1745. See
   dos_sb_mixer.mli. *)

(* Any value written to 00h resets the mixer; 00h reads 00h. *)
let reset_index = 0x00
let reset_read = 0x00

(* An index with no register reads 0Ah and drops writes (DOSBox
   ctmixer_read's default). *)
let unknown_read = 0x0A

(* 0Eh: the stereo switch (bit 1); on the CT1345 also the output filter's
   off switch (bit 5). Bits 4 and 0 read 1, as on the CT1345's volumes. *)
let output_index = 0x0E
let stereo_bit = 0x02
let volume_ones = 0x11

(* Every step of either chip as round(4096 x 10^(dB/20)): two of them
   multiplied give a gain out of 2^24. *)
let step_gain_bits = 12
let gain_unity = 1 lsl (2 * step_gain_bits)

(* ---------- CT1345 ---------- *)

(* The registers of the Creative Hardware Programming Guide's Figure 4-2.
   [ct1345_regs] is the order a snapshot writes them in; [slot] is where
   each is kept. Every use goes through [slot], so the two need not
   agree. *)
type ct1345_reg = Voice | Mic | Input | Output | Master | Fm | Cd | Line

let ct1345_regs = [| Voice; Mic; Input; Output; Master; Fm; Cd; Line |]

let slot = function
  | Voice -> 0 | Mic -> 1 | Input -> 2 | Output -> 3 | Master -> 4 | Fm -> 5 | Cd -> 6 | Line -> 7

let ct1345_reg_of_index = function
  | 0x04 -> Some Voice
  | 0x0A -> Some Mic
  | 0x0C -> Some Input
  | 0x0E -> Some Output
  | 0x22 -> Some Master
  | 0x26 -> Some Fm
  | 0x28 -> Some Cd
  | 0x2E -> Some Line
  | _ -> None

(* A stereo volume holds the left step in bits 7-5 and the right in bits
   3-1. 0Eh holds the stereo switch and the output filter's off switch.
   The filters are kept and read back; they do not change the sound. *)
let volume_bits = 0xEE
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

let read_ones = function
  | Voice | Master | Fm | Cd | Line | Output -> volume_ones
  | Mic | Input -> 0

(* After a write to 00h, and at power-on: the Guide's defaults (0: mono,
   filters on, microphone input, line and microphone at -46dB), except
   that voice, master, FM and CD start at step 7 (0dB) as DOSBox's
   ctmixer_reset sets them. The Guide's step 4 (-11dB) for voice, master
   and FM would play a game that never sets the mixer 22dB below the SB
   2.0. *)
let ct1345_reset = function
  | Voice | Master | Fm | Cd -> volume_bits
  | Mic | Input | Output | Line -> 0

(* Step n of a volume: -(7 - n) x 11/3 dB for n = 1..7, -46dB for 0 (the
   Guide: 0 to 7 is -46dB to 0dB, step 4 is -11dB). *)
let ct1345_gains = [| 21; 325; 496; 757; 1154; 1761; 2686; 4096 |]
let step_mask = 0x7
let left_step v = (v lsr 5) land step_mask
let right_step v = (v lsr 1) land step_mask

(* ---------- CT1745 ---------- *)

(* The new registers 30h-47h, kept by their index less 30h. 30h-3Ah are
   5-bit levels in bits 7-3. *)
let first_new = 0x30
let last_level = 0x3A
let last_new = 0x47
let new_count = last_new - first_new + 1
let level_shift = 3
let level_bits = 0xF8
let full_level = 31

let master_left = 0x30
let master_right = 0x31
let voice_left = 0x32
let voice_right = 0x33
let midi_left = 0x34
let midi_right = 0x35
let cd_left = 0x36
let cd_right = 0x37
let line_left = 0x38
let line_right = 0x39
let mic_level = 0x3A
let output_switches = 0x3C
let input_left_switches = 0x3D
let input_right_switches = 0x3E
let treble_left = 0x44
let bass_right = 0x47

let is_new i = i >= first_new && i <= last_new
let is_level i = i >= first_new && i <= last_level

(* What a new register keeps of a write: a level its bits 7-3, the rest
   every bit. *)
let new_kept i = if is_level i then level_bits else all_bits

(* After a write to 00h, and at power-on (see the .mli). *)
let tone_flat = 0x80
let output_switches_reset = 0x1F
let input_left_reset = 0x15
let input_right_reset = 0x0B

let ct1745_reset i =
  if i >= master_left && i <= cd_right then full_level lsl level_shift
  else if i = output_switches then output_switches_reset
  else if i = input_left_switches then input_left_reset
  else if i = input_right_switches then input_right_reset
  else if i >= treble_left && i <= bass_right then tone_flat
  else 0

(* The CT1345's volumes over the new registers: each side's 4-bit step n
   is the level 2n + 1, which is -(60 - 4n) dB (the Guide: 0 to 15 is
   -60dB to 0dB in 4dB steps). *)
let compat_pair = function
  | 0x04 -> Some (voice_left, voice_right)
  | 0x22 -> Some (master_left, master_right)
  | 0x26 -> Some (midi_left, midi_right)
  | 0x28 -> Some (cd_left, cd_right)
  | 0x2E -> Some (line_left, line_right)
  | _ -> None

let nibble = 0xF
let left_nibble_shift = 4
let level_of_nibble n = (n lsl 1) lor 1
let nibble_of_level l = l lsr 1

(* 0Ah: three bits of microphone level, mapped as DOSBox-staging maps
   them. The microphone has no source here, so only the reads depend on
   it. *)
let mic_index = 0x0A
let mic_bits_1745 = 0x7
let mic_shift = 2
let level_of_mic v = ((v land mic_bits_1745) lsl mic_shift) lor 1
let mic_of_level l = (l lsr mic_shift) land mic_bits_1745

(* Level n of 31 is -(31 - n) x 2 dB. *)
let ct1745_gains =
  [| 3; 4; 5; 6; 8; 10; 13; 16; 21; 26; 33; 41; 52; 65; 82; 103; 130; 163; 205; 258; 325; 410;
     516; 649; 817; 1029; 1295; 1631; 2053; 2584; 3254; 4096 |]

(* ---------- the chips ---------- *)

type ct1745 = {
  regs : int array;               (* 30h-47h, each within [new_kept] *)
  mutable stereo_switch : bool;
}

type file = Ct1345_regs of int array (* by [slot], each within [kept] *) | Ct1745_regs of ct1745

type chip = Ct1345 | Ct1745

type t = { mutable index : int; file : file }

let reset t =
  match t.file with
  | Ct1345_regs regs -> Array.iter (fun reg -> regs.(slot reg) <- ct1345_reset reg) ct1345_regs
  | Ct1745_regs c ->
    Array.iteri (fun k _ -> c.regs.(k) <- ct1745_reset (first_new + k)) c.regs;
    c.stereo_switch <- false

let create chip =
  let file =
    match chip with
    | Ct1345 -> Ct1345_regs (Array.make (Array.length ct1345_regs) 0)
    | Ct1745 -> Ct1745_regs { regs = Array.make new_count 0; stereo_switch = false }
  in
  let t = { index = reset_index; file } in
  reset t;
  t

let index t = t.index
let set_index t v = t.index <- v

let level c i = c.regs.(i - first_new) lsr level_shift
let set_level c i l = c.regs.(i - first_new) <- l lsl level_shift

let write t ~before v =
  let i = t.index in
  if i = reset_index then begin
    before ();
    reset t
  end
  else
    match t.file with
    | Ct1345_regs regs ->
      (match ct1345_reg_of_index i with
       | None -> ()
       | Some reg ->
         before ();
         regs.(slot reg) <- v land kept reg)
    | Ct1745_regs c ->
      (match compat_pair i with
       | Some (l, r) ->
         before ();
         set_level c l (level_of_nibble ((v lsr left_nibble_shift) land nibble));
         set_level c r (level_of_nibble (v land nibble))
       | None ->
         if i = mic_index then begin
           before ();
           set_level c mic_level (level_of_mic v)
         end
         else if i = output_index then begin
           before ();
           c.stereo_switch <- v land stereo_bit <> 0
         end
         else if is_new i then begin
           before ();
           c.regs.(i - first_new) <- v land new_kept i
         end)

let bit_if b v = if b then v else 0

let read t =
  let i = t.index in
  if i = reset_index then reset_read
  else
    match t.file with
    | Ct1345_regs regs ->
      (match ct1345_reg_of_index i with
       | None -> unknown_read
       | Some reg -> regs.(slot reg) lor read_ones reg)
    | Ct1745_regs c ->
      (match compat_pair i with
       | Some (l, r) ->
         (nibble_of_level (level c l) lsl left_nibble_shift) lor nibble_of_level (level c r)
       | None ->
         if i = mic_index then mic_of_level (level c mic_level)
         else if i = output_index then volume_ones lor bit_if c.stereo_switch stereo_bit
         else if is_new i then c.regs.(i - first_new)
         else unknown_read)

let stereo t =
  match t.file with
  | Ct1345_regs regs -> regs.(slot Output) land stereo_bit <> 0
  | Ct1745_regs c -> c.stereo_switch

(* A source's volume times the master volume, left and right. *)
let ct1345_pair regs reg =
  let v = regs.(slot reg) and m = regs.(slot Master) in
  ( ct1345_gains.(left_step v) * ct1345_gains.(left_step m),
    ct1345_gains.(right_step v) * ct1345_gains.(right_step m) )

let ct1745_pair c (l, r) =
  ( ct1745_gains.(level c l) * ct1745_gains.(level c master_left),
    ct1745_gains.(level c r) * ct1745_gains.(level c master_right) )

let dac_gains t =
  match t.file with
  | Ct1345_regs regs -> ct1345_pair regs Voice
  | Ct1745_regs c -> ct1745_pair c (voice_left, voice_right)

let fm_gains t =
  match t.file with
  | Ct1345_regs regs -> ct1345_pair regs Fm
  | Ct1745_regs c -> ct1745_pair c (midi_left, midi_right)

(* ---------- snapshot ---------- *)

module C = Dos_snap_codec

let put_reg w v = C.put_u8 w ~what:"SB mixer register" C.byte v

let get_reg r ~kept_bits =
  let v = C.get_u8 r ~what:"SB mixer register" C.byte in
  if v land lnot kept_bits <> 0 then C.fail "SB mixer register holds bits it does not keep";
  v

let write_state w t =
  C.put_u8 w ~what:"SB mixer index" C.byte t.index;
  match t.file with
  | Ct1345_regs regs -> Array.iter (fun reg -> put_reg w regs.(slot reg)) ct1345_regs
  | Ct1745_regs c ->
    Array.iter (put_reg w) c.regs;
    C.put_bool w c.stereo_switch

let read_state r t =
  t.index <- C.get_u8 r ~what:"SB mixer index" C.byte;
  match t.file with
  | Ct1345_regs regs ->
    Array.iter (fun reg -> regs.(slot reg) <- get_reg r ~kept_bits:(kept reg)) ct1345_regs
  | Ct1745_regs c ->
    Array.iteri (fun k _ -> c.regs.(k) <- get_reg r ~kept_bits:(new_kept (first_new + k))) c.regs;
    c.stereo_switch <- C.get_bool r
