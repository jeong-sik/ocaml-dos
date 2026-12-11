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

    {b Range.} Input values are 16-bit samples, a little past them where
    interpolation overshoots. The state stops at 256 times full scale
    (48 dB, the resonance's limit less its DC cut), so no bank and no
    input makes an integer overflow; the output can then exceed 16 bits
    and the mixer clips it. *)

type t

val create : unit -> t
(** At rest, with the cutoff at 0: {!set} before {!run}. *)

val set : t -> turns:int -> q_cb_q8:int -> unit
(** The cutoff as a part of the sample rate in 2^-32, from above 0 to
    0.45 of it; the resonance in 1/256 cB. The state stays. *)

val prime : t -> int -> unit
(** The state the filter settles at after an input that stood still at
    this value: the output starts at the value's DC level. [prime t 0]
    puts the filter at rest. *)

val run : t -> int -> int
(** One sample through the filter. *)
