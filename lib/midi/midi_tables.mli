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

val frac_bits : int
(** 8: the fraction bits of [cents_q8] and [cb_q8]. *)

val ratio_q32 : cents_q8:int -> int
(** 2^(cents / 1200) in Q32, for an offset of [cents_q8 / 256] cents.
    Between two whole cents the ratio is interpolated linearly, an error
    below 1e-7 of the value. Raises [Invalid_argument] past 24 octaves up
    or down: no synthesizer here asks for that. *)

val gain_q30 : cb_q8:int -> int
(** 10^(-cB / 200) in Q30 for an attenuation of [cb_q8 / 256] centibels,
    linearly interpolated between whole centibels. 0 cB and less is
    [q30]; past {!silent_cb} it is 0. *)

val silent_cb : int
(** 1440 cB (144 dB), the end of the attenuation table: a 16-bit sample
    is below one step long before it. *)

val samples_of_timecents : rate:int -> int -> int
(** [rate] x 2^(tc / 1200) rounded: the length of a time of [tc] timecents
    at [rate] samples a second. Raises [Invalid_argument] past 2^24
    seconds or below 2^-24. *)

val rounding_margin : unit -> float
(** The smallest distance, over every entry of every table here, between
    the unrounded value and the nearest rounding boundary (a half), in
    units of the last place kept. *)
