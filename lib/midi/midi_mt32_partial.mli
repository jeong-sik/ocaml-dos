(** One of the device's 32 partials while it sounds (RFC 0009 「MT-32:
    LA 합성」): a wave generator moved by a TVA, a TVF and a TVP, and the
    pan it is mixed at (Munt Partial.cpp describes it).

    Each sample the TVA moves first, then the TVP, which has the TVA
    follow the volume when it updates the pitch, then the TVF; the wave
    generator takes what changed and makes the sample. A PCM partial
    runs no TVF.

    A synthesised wave starts with a pulse width of the partial's pulse
    width (0-100 on the scale 0-255) plus (velocity - 64) x (pulse
    velocity - 7), within 0-255, and a resonance of the TVF resonance
    plus 1. The second partial of a ring-modulated pair reads a PCM
    wave without interpolation (Munt LA32WaveGenerator.cpp:439-444
    found this in recordings). *)

type t

val start : index:int -> Midi_mt32_rom.t -> Midi_mt32_note.t -> pan:int -> t
(** Partial [index] (0-31) plays a note, mixed at pan [pan] (0-14,
    right to left): a sample [s] gives [s x pan / 14] to the left and
    [s x (14 - pan) / 14] to the right, each share rounded to 1/8192.
    Partials 4-7, 12-15, 20-23 and 28-31 are mixed with the sign
    turned over (Munt Partial.cpp:206-209). *)

val index : t -> int

val sounding : t -> bool
(** False once the TVA has ended or a PCM wave that does not loop has
    run out. *)

val next : t -> int
(** Moves one sample on and gives the wave generator's sample, before
    the pan. *)

val left : t -> int -> int
val right : t -> int -> int
(** A sample's share on each side. *)

val start_decay : t -> unit
(** Note-off: the TVA, the TVF and the TVP go to their release. *)

val start_abort : t -> unit
(** The TVA's fast fall, after which the partial stops sounding. *)
