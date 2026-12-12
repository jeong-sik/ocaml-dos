(** The TVA of one partial (RFC 0009 「MT-32: LA 합성」): its amplitude
    envelope, run on an LA32 ramp the way the device's processor runs it
    (Munt TVA.cpp describes it).

    The amplitude is a level 0-255 (1/16 octave each). A note starts
    from a basic level: 155 less what the master volume, the part's
    volume and expression, a rhythm key's level, the bias points, the
    TVA level and the velocity take off, then half the TVF resonance.
    The second partial of a ring-modulated pair keeps the first four.
    The envelope adds its levels L1-L4 (0-100) to the basic level and
    moves to each in its time T1-T4: a ramp whose speed is
    [time_log distance - time], so that a time t takes about
    2^(7 + t / 8) samples whatever the distance. The velocity changes
    T1 and the key T2-T4: shorter above the middle, longer below. L4 is
    held while the note sounds, and follows the volume; a note-off falls
    to 0 in T5, which neither changes. An L4 of 0 ends the note once the
    levels before it are passed. *)

type t

val create : unit -> t

val reset : t -> Midi_mt32_note.t -> unit
(** Starts the envelope of a note. *)

val next : t -> Midi_mt32_note.t -> int
(** Moves one sample on and gives the attenuation, in 1/4096 octave,
    for {!Midi_mt32_wave.set_attenuation}: 264 at level 255, 65544 at
    level 0. *)

val recalc_sustain : t -> Midi_mt32_note.t -> unit
(** Moves a held L4 to the present volume and expression. The partial
    calls it each time the TVP updates the pitch. *)

val start_decay : t -> Midi_mt32_note.t -> unit
(** Note-off: falls to 0 in T5, unless already falling. *)

val start_abort : t -> unit
(** Moves at the fastest speed to level 64, down or up, then ends: the
    device frees a partial this way. *)

val playing : t -> bool
(** False once the envelope has ended. *)
