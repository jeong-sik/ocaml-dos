(** The SoundFont 2 voice's envelopes and LFOs (9.1.6, 9.1.7), counted in
    samples. Times come in as sample counts already ({!Midi_tables.samples_of_timecents}). *)

(** The volume envelope. Delay, then an attack straight in amplitude from
    0 to 1, a hold at 1, a decay straight in decibels to the sustain
    attenuation at 100 dB per decay time, sustain, and on release a fall
    straight in decibels at 100 dB per release time. At 96 dB of
    attenuation the voice is done (9.1.7: the EMU8000 jumps to zero
    there). *)
module Vol : sig
  type t

  val create : unit -> t
  (** A finished envelope. *)

  val start :
    t -> delay:int -> attack:int -> hold:int -> decay:int -> sustain_cb:int -> release:int -> unit
  (** Key on. [sustain_cb] is the sustain attenuation in centibels. *)

  val release : t -> unit
  (** Key off; nothing when already released or finished. *)

  val set_release : t -> int -> unit
  (** A new release time in samples, for the remaining fall. *)

  val advance : t -> int -> unit
  (** Moves on by that many samples. *)

  val gain_q30 : t -> int
  val finished : t -> bool
  val releasing : t -> bool
end

(** The modulation envelope: the same phases on a level of 0-1, the
    attack, decay and release straight in that level, 100% per time
    (8.1.2: 25-30). Its sustain is a level below the peak. *)
module Mod : sig
  type t

  val create : unit -> t

  val start :
    t -> delay:int -> attack:int -> hold:int -> decay:int -> sustain_q16:int -> release:int -> unit

  val release : t -> unit
  val advance : t -> int -> unit

  val level_q16 : t -> int
  (** 0 to [Midi_tables.q16]. *)
end

(** A triangle LFO: 0 during its delay, then up to 1 at a quarter period,
    down to -1, up again (9.1.6). *)
module Lfo : sig
  type t

  val create : unit -> t
  val start : t -> delay:int -> step_q32:int -> unit
  (** [step_q32]: the part of a period it moves each sample, in 2^-32. *)

  val advance : t -> int -> unit
  val value_q16 : t -> int
  (** -[Midi_tables.q16] to [Midi_tables.q16]. *)
end

val turns_q32 : rate:int -> cents_q8:int -> int
(** A frequency given in absolute cents (0 is 8.176 Hz, MIDI key 0) as
    the part of a turn it moves each of [rate] samples a second, in
    2^-32. Raises [Invalid_argument] at 16 octaves (19200 cents) and
    above; the voice keeps its cutoffs and LFOs far below. *)
