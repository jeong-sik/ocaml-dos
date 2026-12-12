(** Integer tables of the MT-32 model (RFC 0009 「MT-32: LA 합성」).

    Pitch and attenuation are counted in 1/4096 octave ({!octave}), as
    the LA32 counts them: an attenuation of 4096 halves a sample, a
    pitch 4096 higher doubles its frequency. Levels (the TVA's amplitude,
    the TVF's cutoff) are counted 0-255, a step of 1/16 octave.

    Tables made from a formula are computed once in floating point and
    rounded; {!rounding_margin} shows that no entry lies near a rounding
    boundary, as for {!Midi_tables}. Tables that are data of the device
    (read from its ROM or measured from its output) are written out; each
    names where Munt (mt32emu/src, f5b968c) gives it. *)

val octave : int
(** 4096. *)

val silence : int
(** 30 octaves: the attenuation from which {!gain_q30} is 0. *)

val gain_q30 : int -> int
(** 2^(-a / 4096) in Q30 for an attenuation [a] of 0 or more: {!Midi_tables.q30}
    at 0, halved every {!octave}, 0 from 30 octaves down. Raises
    [Invalid_argument] for a negative [a]. *)

val ramp_step : int -> int
(** The step of an LA32 ramp of speed 0-127, in 1/2^18 of a level a
    sample: 2^((speed + 24) / 8) as the chip makes it, from 2^(k / 8)
    kept with 12 fraction bits, plus 1/8, rounded down (Munt
    LA32Ramp.cpp:86-97). So a step is up to 7/8 of a unit under the
    formula: speed 1 is 8, not 8.7. Speed 127 crosses a level in under a sample,
    speed 0 takes 2^15 samples. *)

val time_log : int -> int
(** 64 + 8 log2 x for x 1-255, rounded up; 64 for 0. The device keeps
    this table in its control ROM (Munt Tables.cpp:43-47): a ramp of
    speed [time_log d - t] crosses [d] levels in about 2^(7 + t / 8)
    samples, whatever [d]. *)

val level_cut : int -> int
(** The levels a volume of 0-100 takes off an amplitude:
    (2 - log10 (v + 1)) x 128 + 1, rounded down, at most 255. 100 takes
    off 0, 0 takes off 255. A control ROM table (Munt Tables.cpp:34-41). *)

val master_cut : int -> int
(** The levels a master volume of 0-100 takes off: 255 for 0, else
    106.31 - 16 log2 v rounded down. A control ROM table (Munt
    Tables.cpp:65-69). *)

val pulse_width : int -> int
(** A pulse width of 0-100 on the scale 0-255, rounded. *)

val bias_amp : int -> int
(** The TVA bias level 0-12 as a factor in 1/32: 255 for 0 (-12) down to
    0 for 12. A control ROM table (Munt TVA.cpp:35). *)

val bias_cutoff : int -> int
(** The TVF bias level 0-14 (-7 to +7) as a factor (Munt TVF.cpp:60,
    measured on an LAPC-I). *)

val cutoff_keyfollow : int -> int
(** The TVF key follow 0-16 in 1/21 (Munt TVF.cpp:65). *)

val pitch_keyfollow : int -> int
(** The pitch key follow 0-16 in 1/8192: -1, -1/2, -1/4, 0, 1/8 … 2 and
    the two stretched tunings s1, s2 (Munt TVP.cpp:38, the manual's
    list). *)

val pitch_divisor : int -> int
(** The eight divisors of the TVP's glide times (Munt TVP.cpp:32): 2^(i/8)
    apart, a time of 8 more doubling the glide. *)

val resonance_decay : int -> int
(** The decay of the resonance sine for resonance 1-31, by groups of
    four (Munt Tables.cpp:93, measured). *)

val pan_master : int -> int
val pan_slave : int -> int
(** The pan 0-14 of the first and second partial of a pair mixed with
    separate pans, before doubling (Munt Partial.cpp:34-35). *)

val pan_factor : int -> int
(** The share of a pan step 0-14 in 1/8192: [i x 8192 / 14] rounded. *)

val key_pitch : int -> int
(** A key's distance from middle C (key 60) in 1/4096 octave: [(key -
    60) x 4096 / 12] rounded. *)

val rounding_margin : unit -> float
(** The smallest distance, over the entries computed here in floating
    point, between the value before rounding and the nearest boundary
    where the rounding would change, in units of the last place kept. *)
