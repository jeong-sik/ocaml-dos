(** The TVP of one partial (RFC 0009 「MT-32: LA 합성」): its pitch, a
    base pitch and an envelope with an LFO (Munt TVP.cpp describes it).

    The base pitch adds the key through the pitch keyfollow, the coarse
    and fine tune of the partial, the patch's fine tune and the wave's
    own pitch (37133 for a square, 33037 for a sawtooth, the ROM's word
    for a PCM wave). The envelope moves an offset to its levels L0-L4
    (50 adds nothing; the depth scales them, and the velocity lowers
    them) in straight lines, each over its time T1-T4. Once at L3 the
    LFO swings it up and down in a triangle, as deep as the LFO depth
    plus the modulation wheel; a note-off takes it to L4 in T4. Master
    tune and pitch bend add to the result.

    The processor updates the pitch on a 500 kHz timer; a "big tick" is
    256 of its ticks. Here it updates every 8 samples, 125 ticks; Munt
    picks 8-11 samples at random to copy the device's uneven timing. *)

type t

val create : unit -> t

val base_pitch : Midi_mt32_note.t -> int
(** 0-59392, in 1/4096 octave. *)

val reset : t -> Midi_mt32_note.t -> unit

val next : t -> Midi_mt32_note.t -> bool
(** Moves one sample on. True when it updated {!pitch}: the partial then
    has the TVA follow the volume ({!Midi_mt32_tva.recalc_sustain}). *)

val pitch : t -> int
(** 0-59392, for {!Midi_mt32_wave.set_pitch}. *)

val start_decay : t -> unit
(** Note-off: the LFO stops and the offset goes to L4 in T4. *)
