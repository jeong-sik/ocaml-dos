(** Integer tables for the synthesizers (RFC 0009 「정수로 합성한다」).

    Everything that makes a sample is integer arithmetic, so a host gives
    the same samples as any other: OCaml on arm64 fuses [a *. b +. c] into
    one rounding (fmadd), amd64 rounds twice. The tables below are computed
    once in floating point and rounded; {!rounding_margin} shows that no
    entry lies near a rounding boundary, so any libm, fused or not, gives
    the same integers.

    Fixed-point conventions:
    - a gain or a ratio below 2 is Q30: [1 lsl 30] is 1.0;
    - a pitch ratio is Q32: [1 lsl 32] is 1.0;
    - pitch offsets are in 1/256 cent ([cents_q8]), attenuations in 1/256
      centibel ([cb_q8]). *)

val q30 : int
(** [1 lsl 30]. *)

val q32 : int
(** [1 lsl 32]. *)

val q16 : int
(** [1 lsl 16]. *)

val frac_bits : int
(** 8: the fraction bits of [cents_q8] and [cb_q8]. *)

val ratio_q32 : cents_q8:int -> int
(** 2^(cents / 1200) in Q32, for an offset of [cents_q8 / 256] cents.
    Between two whole cents the ratio is interpolated linearly. From 8
    octaves down to 24 up the error is below 1e-7 of the value; further
    down the Q32 grid leaves an error of one unit, 2^-32, which is 1e-7 of
    the value 9 octaves down and 4e-3 of it 24 octaves down.

    The offset must lie from 24 octaves down (included) to 24 up
    (excluded); outside, [Invalid_argument]. Callers clamp what comes from
    a file or a modulator to a narrower range first. *)

val gain_q30 : cb_q8:int -> int
(** 10^(-cB / 200) in Q30 for an attenuation of [cb_q8 / 256] centibels,
    linearly interpolated between whole centibels. 0 cB and less is
    [q30]; past {!silent_cb} it is 0. *)

val silent_cb : int
(** 1440 cB (144 dB), the end of the attenuation table: a 16-bit sample
    is below one step long before it. *)

val samples_of_timecents : rate:int -> int -> int
(** [rate] x 2^(tc / 1200) rounded: the length of a time of [tc] timecents
    at [rate] samples a second. [tc] must lie from -28800 (2^-24 s,
    included) to 28800 (2^24 s, excluded); outside, [Invalid_argument].
    Callers clamp what comes from a file to the SoundFont 2 ranges
    (8.1.3) first. *)

val cb_q8_of_gain : int -> int
(** The smallest attenuation, in 1/256 cB, whose {!gain_q30} is at most a
    Q30 gain: {!gain_q30}'s inverse. A gain of 1 or more is 0. *)

val concave_q16 : int -> int
(** The SoundFont 2 concave controller curve (8.2.4) at 0-127, in Q16:
    0 at 0, 1 at 127, and [960 cB x concave_q16 (127 - v)] is
    [40 log10 (v / 127)] dB. *)

val convex_q16 : int -> int
(** The concave curve turned end for end: [1 - concave_q16 (127 - v)]. *)

val turn : int
(** 65536: a whole turn of {!sin_q30}'s phase. *)

val sin_q30 : int -> int
(** The sine of [phase / turn] of a turn, in Q30, from a table of 2^14
    points a quarter turn. *)

val cos_q30 : int -> int

val rounding_margin : unit -> float
(** The smallest distance, over every entry of every table here, between
    the unrounded value and the nearest rounding boundary (a half), in
    units of the last place kept. *)
