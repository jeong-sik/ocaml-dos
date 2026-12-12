(** An LA32 ramp (RFC 0009 「MT-32: LA 합성」): a value the chip moves
    towards a target on its own, one step a sample, and the interrupt it
    raises when it gets there. The TVA drives the amplitude with one, the
    TVF the cutoff with another.

    The device's processor sets a ramp with two bytes, as Munt describes
    them (LA32Ramp.cpp:19-50):

    - the target, a level 0-255;
    - the increment. 0 holds the value where it is and raises nothing.
      Otherwise bit 7 is the direction (set: down) and bits 0-6 the speed
      ({!Midi_mt32_tables.ramp_step}); a step down is one unit larger
      than the same speed up.

    Each sample the value moves one step in the ramp's direction. When it
    reaches or passes the target it is set to the target, and the
    interrupt comes {!interrupt_delay} samples later. A
    value already past the target in the ramp's direction is thus set to
    it on the first sample. A ramp that keeps running after its interrupt
    raises another one {!interrupt_delay} + 1 samples later. *)

type t

val fraction_bits : int
(** 18: the value is a level with this many fraction bits. *)

val interrupt_delay : int
(** 7 samples, the time the device's processor takes to answer (Munt
    LA32Ramp.cpp:59-70 matched it to recordings). *)

val create : unit -> t
(** At 0, holding. *)

val start : t -> target:int -> increment:int -> unit
(** A new ramp from the present value; any interrupt not yet raised is
    forgotten. [target] and [increment] are bytes 0-255; outside,
    [Invalid_argument]. The device's registers hold bytes, so a caller
    that works out a byte (Munt's [Bit8u(-t)]) takes it modulo 256
    itself. *)

val next : t -> int
(** Moves one sample on and gives the value, a level shifted left by
    {!fraction_bits}. *)

val interrupt : t -> bool
(** Whether the last {!next} raised the interrupt. *)

val reset : t -> unit
(** Back to 0, holding. *)
