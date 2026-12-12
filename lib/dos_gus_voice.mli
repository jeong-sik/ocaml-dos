(** One voice of the Gravis UltraSound's GF1 (RFC 0008, stage 6b): its
    registers 00h-0Dh (read at 80h-8Dh), its wave position and volume ramp
    frame by frame, its IRQ flags and its sample. {!Dos_gus} holds 32 of
    them and runs the active ones once a frame.

    A voice has two counters run by one rule: the wave position, in
    1/512 of a sample (a 20-bit address, then 9 bits of fraction), and
    the volume, in 1/512 of a step of the 12-bit log volume. Each frame a
    counter that is not stopped (control bits 0 and 1 clear) moves by its
    increment, up or down as bit 6 says. When it reaches or passes its end
    (or, going down, its start) it sets its IRQ flag if bit 5 asks. Then,
    with bit 3, it loops carrying the overshoot: from the other limit, or
    with bit 4 back from the same limit the other way. Without bit 3 it
    stops (bit 0) at the limit. With the
    volume control's rollover bit (bit 2) and no wave loop, the wave sets
    its flag and runs on, flagging again every frame it is past the end.
    A counter wraps at its width, 29 bits and 21. The SDK 2.10 gives the
    bits and that "A voice's loop enable bit takes precedence over the
    rollover". The rule, overshoot included, behaves as DOSBox-staging's
    does (GPL, compared for behaviour only); the code was written from the
    SDK and a behaviour spec.

    The wave's increment is the frequency control (01h) bits 15-1: bits
    15-10 whole samples, 9-1 the fraction; bit 0 is not used. The volume
    ramp adds 06h bits 5-0 x 512 / 8^(bits 7-6) every frame (DOSBox-staging;
    the SDK adds bits 5-0 every 1st, 8th, 64th or 512th frame, the same
    sum over 512 frames). The ramp's start and end (07h, 08h) are the
    volume's top eight bits.

    The level is the sample at the position's address and the next one,
    interpolated by the fraction (the SDK: "the GF1 will interpolate data
    at points beyond the end point"). 8-bit samples are signed bytes;
    16-bit ones are little-endian words, word bits 16-0 of the address in
    the 256KB bank of bits 19-18. The volume is 0.0235 dB a step below full
    scale, volume 0 silent (MAME and DOSBox-staging). Pan 0 is full left
    and 15 full right at constant power, 7 the middle (DOSBox-staging; the
    SDK's patch format says the balance keeps "total output power"
    constant). *)

type t

(** The voice registers 00h-0Dh. *)
type register =
  | Wave_control    (** 00h *)
  | Frequency       (** 01h *)
  | Start_high      (** 02h *)
  | Start_low       (** 03h *)
  | End_high        (** 04h *)
  | End_low         (** 05h *)
  | Ramp_rate       (** 06h *)
  | Ramp_start      (** 07h *)
  | Ramp_end        (** 08h *)
  | Volume          (** 09h *)
  | Position_high   (** 0Ah *)
  | Position_low    (** 0Bh *)
  | Pan             (** 0Ch *)
  | Volume_control  (** 0Dh *)

val register : int -> register option
(** The register a write number (00h-0Dh) selects. *)

val create : unit -> t
(** A voice after a master reset: both counters stopped (bit 0), every
    register zero, pan 7 (the middle, DOSBox-staging). *)

val copy : t -> t

val write : t -> register -> int -> unit
(** [write t r v]: a 16-bit write of [r]. An 8-bit register takes the
    high byte. The position registers' high words keep bits 12-0. Writing
    a control register sets its IRQ flag when bits 7 and 5 are both set
    and clears it otherwise (DOSBox-staging). *)

val read : t -> register -> int
(** The 16 bits [r] reads at its number plus 80h, an 8-bit register in the
    high byte. The controls read their IRQ flag in bit 7; the volume reads
    the 12 bits of its position in bits 15-4. *)

val wave_irq : t -> bool
val volume_irq : t -> bool

val clear_irqs : t -> unit
(** Both flags down: what a read of 8Fh does to the voice it reports. *)

val run : t -> int -> unit
(** [run t n] moves the voice [n] frames. It is the same as [n] calls of
    {!step}, done in jumps from one limit to the next. *)

val step : t -> unit
(** One frame. *)

val frames_to_irq : t -> int option
(** The frames until a counter whose IRQ is enabled and not already
    flagged next reaches a limit; [None] if none will. *)

val output : t -> dram:Bytes.t -> int * int
(** The voice's left and right level at its position, as signed 16-bit
    values. *)

(** {1 Snapshot} *)

val write_state : Dos_snap_codec.writer -> t -> unit
val read_state : Dos_snap_codec.reader -> t
