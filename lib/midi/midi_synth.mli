(** A MIDI sound module (RFC 0009): MIDI bytes in, PCM samples out, one
    sample at a time.

    {b Time.} {!sample} makes the next sample. A byte given to {!byte}
    takes effect from the next sample on, so a byte's time is the number
    of samples made before it: the same bytes between the same samples
    always give the same samples. Nothing here reads a clock.

    {b Output.} Each sample has a left and a right value, panned linearly:
    a voice of level [v] at pan [p] (0 left .. 1 right) gives [v * (1 - p)]
    left and [v * p] right. {!mono} is their sum, the voices' levels
    whatever their pan. All three are clipped to 16 bits; {!clipped}
    counts the samples where any of them was. The devices that make
    sound are {!General_midi} and, with RFC 0009's later stages, the MT-32;
    {!Silent} is always 0. *)

type device =
  | Silent
      (** No sound data: bytes are read and dropped, every sample is 0. *)
  | General_midi of Midi_sf2.t
      (** General MIDI from a SoundFont 2 bank ({!Midi_gm}). *)

type t

val create : rate:int -> device -> t
(** A module making [rate] samples a second, at power-on. Raises
    [Invalid_argument] unless [rate] is positive. *)

val rate : t -> int

val byte : t -> int -> unit
(** One MIDI byte, 0-255. *)

val sample : t -> unit
(** Makes the next sample. *)

val left : t -> int
val right : t -> int
val mono : t -> int
(** The last sample; 0 before the first {!sample}. *)

val clipped : t -> int
(** Samples so far with a value past the 16-bit range. *)

val dropped_sysex : t -> int
(** System exclusive messages too long to read ({!Midi_parser.sysex_limit}). *)
