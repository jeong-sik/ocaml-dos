(** A MIDI sound module (RFC 0009): MIDI bytes in, PCM samples out, one
    sample at a time.

    {b Time.} {!sample} makes the next sample. A byte's time is the
    number of samples made before it ({!byte}): the same bytes between
    the same samples always give the same samples. Nothing here reads a
    clock. General MIDI acts on a message from the next sample on. The
    MT-32 plays messages at its own 32000 Hz samples, one a sample, on a
    grid from time 0 ({!create}'s [tick]); at a higher rate a message
    may wait a sample or more ({!Midi_mt32.render}).

    {b Output.} Each sample has a left and a right value, panned linearly:
    a voice of level [v] at pan [p] (0 left .. 1 right) gives [v * (1 - p)]
    left and [v * p] right, so their sum is the voices' levels whatever
    their pan. Both are clipped to 16 bits; {!clipped} counts the samples
    where either was. A mono listener takes their average, as a mixer
    does for any stereo source. The devices that make sound are
    {!General_midi} and {!Mt32}; {!Silent} is always 0. *)

type device =
  | Silent
      (** No sound data: bytes are read and dropped, every sample is 0. *)
  | General_midi of Midi_sf2.t
      (** General MIDI from a SoundFont 2 bank ({!Midi_gm}). *)
  | Mt32 of Midi_mt32_rom.t
      (** A Roland MT-32 or CM-32L from its ROMs ({!Midi_mt32}). Its pan
          is the device's (RFC 0009) and half its partials mix with their
          sign turned over, so the linear pan above does not hold for
          it. *)

type t

val kind : device -> Midi_settings.kind option
(** The settings a device keeps; [None] for {!Silent}. *)

val create : rate:int -> tick:int -> ?settings:Midi_settings.t -> device -> t
(** A module making [rate] samples a second, silent, whose first sample
    is the [tick]th since time 0. It starts from [settings] (taken over,
    not copied), or at power-on; {!Silent} keeps only their parser. The
    MT-32 puts its chip samples on the grid that [tick] gives; General
    MIDI counts every time from a note's start and needs none. Raises
    [Invalid_argument] unless [rate] is positive and [tick] is not
    negative, or if [settings] are not of [device]'s {!kind}. *)

val settings : t -> Midi_settings.t option
(** A copy of what the bytes so far left behind; [None] for {!Silent}.
    An MT-32 has not yet applied what it holds in its queue. Feeding the
    copy does not reach the module. *)

val rate : t -> int

val byte : t -> int -> unit
(** One MIDI byte, 0-255. *)

val sample : t -> unit
(** Makes the next sample. *)

val left : t -> int
val right : t -> int
(** The last sample; 0 before the first {!sample}. *)

val clipped : t -> int
(** Samples so far with a value past the 16-bit range. *)

type dropped = {
  sysex : int;
      (** system exclusive messages cut off or too long to read
          ({!Midi_parser.dropped_sysex}), those before the module started
          included when it started from settings *)
  data_bytes : int;
      (** system exclusive data bytes the MT-32 wrote nowhere, on its
          display area or on no area ({!Midi_mt32.dropped_bytes}); 0 for
          the other devices *)
  queue_full : int;
      (** messages the MT-32 dropped because its queue was full
          ({!Midi_mt32.overflowed}); 0 for the other devices *)
}

val dropped : t -> dropped
(** What the module did not play so far. *)
