(** A two-pole resonant low-pass filter in integers: the SoundFont 2
    voice's filter (9.1.3), as the low-pass of R. Bristow-Johnson's "Audio
    EQ Cookbook". A resonance of 0 cB is flat up to the cutoff (Q = 1/sqrt
    2); a resonance of r cB peaks r cB above the DC gain, and the DC gain
    sits r/2 cB below unity. *)

type t

val create : unit -> t
val reset : t -> unit
(** Clears the memory of past samples. *)

val set : t -> turns:int -> q_cb_q8:int -> unit
(** The cutoff as a part of the sample rate in 2^-32 (below a half), the
    resonance in 1/256 cB. *)

val run : t -> int -> int
(** One sample through the filter. *)
