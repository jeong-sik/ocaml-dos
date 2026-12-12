(** The TVF of one partial (RFC 0009 「MT-32: LA 합성」): the cutoff of
    its synthesised wave, a base cutoff and an envelope on an LA32 ramp
    (Munt TVF.cpp describes it). A PCM partial has no TVF.

    The base cutoff (0-255) comes from the TVF cutoff (0-100), the key
    through the TVF keyfollow less the pitch keyfollow, the bias point,
    and a ceiling that falls as the note's pitch rises: a cutoff above
    the middle keeps cutoff + pitch / 16 at 3584 (in 1/16 of a level)
    or under. The envelope's levels L1-L4 are scaled by the depth,
    raised or lowered by the velocity and the key, and added to it. Its
    times T1-T4 run as the TVA's do, each changed by the key; T5, the
    fall after note-off, does not follow the key. *)

type t

val create : unit -> t

val reset : t -> Midi_mt32_note.t -> base_pitch:int -> unit
(** Starts the envelope of a note whose pitch before its envelope is
    [base_pitch] ({!Midi_mt32_tvp.base_pitch}). *)

val base_cutoff : t -> int
(** 0-255. *)

val next : t -> Midi_mt32_note.t -> int
(** Moves one sample on and gives the cutoff for
    {!Midi_mt32_wave.set_cutoff}: the base cutoff plus the envelope, at
    most level 240, with {!Midi_mt32_ramp.fraction_bits} fraction bits. *)

val start_decay : t -> Midi_mt32_note.t -> unit
(** Note-off: falls to 0 in T5, unless already falling. *)
