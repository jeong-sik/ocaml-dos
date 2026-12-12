(** A two-pole resonant low-pass filter in integers: the SoundFont 2
    voice's filter (9.1.3, 8.1.3: 8 and 9), as a state variable filter
    with trapezoidal integrators (A. Simper, "Solving the continuous SVF
    equations using trapezoidal integration and equivalent currents",
    Cytomic, 2013).

    The state is the charge of the two integrators, so a cutoff that
    moves between samples moves the sound smoothly; nothing is
    recomputed from past outputs.

    {b Resonance} r cB: above 0, Q = 10^(r/200), so the gain at the
    cutoff stands r cB above the gain at DC. At 0 and below, Q = 1/sqrt 2,
    flat up to the cutoff. The gain at DC is r/2 cB below unity (9.1.3).
    The step from 0 to the smallest resonance above it is a step in the
    gain at the cutoff, from -3 dB to 0 dB over DC, as 8.1.3 reads.

    {b Precision.} The input is scaled by the DC gain to 1/256 of a
    sample step, so a quiet input through a high resonance keeps its
    shape. Each step's rounding can leave a still input's output a few
    hundredths of a step off its DC level, circling it.

    {b Range.} Input values are 16-bit samples, a little past them where
    interpolation overshoots. The state stops at 256 times full scale
    (48 dB, the resonance's limit less its DC cut), so no bank and no
    input makes an integer overflow; the output can then exceed 16 bits
    and the mixer clips it. *)

type t

val create : unit -> t
(** At rest, with the cutoff at 0: {!set} before {!run}. *)

val set : t -> turns:int -> q_cb_q8:int -> glide:int -> unit
(** The cutoff as a part of the sample rate in 2^-32, from above 0 to
    0.45 of it; the resonance in 1/256 cB. The state stays. The cutoff
    and Q change at once; the gain at DC moves straight to its new value
    across the next [glide] samples, so a resonance that jumps does not
    jump the level (a cutoff near the top of the band would follow the
    jump within a sample). The first [set] after {!reset}, or one with
    [glide <= 0], takes the gain at once. *)

val reset : t -> unit
(** The filter at rest, its coefficients kept; a glide under way ends
    at its target. *)

val run : t -> int -> int
(** One sample through the filter. *)
