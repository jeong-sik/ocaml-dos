(** An MT-32 timbre, read from its 246 bytes in the device's memory
    (RFC 0009 「MT-32: LA 합성」): a common part and four partials.

    The layout and each field's range are the MT-32's (Owner's Manual
    timbre parameters; Munt Structures.h:47-109 lists them). A byte above
    its field's range reads as the top of the range, as the device
    clamps what SysEx writes there. *)

(** How the two partials of a pair (1 and 2, 3 and 4) are joined. *)
type mix =
  | Sum  (** each partial sounds on its own *)
  | Ring_and_first  (** the first partial, plus the ring modulation of both *)
  | Ring  (** only the ring modulation of both *)
  | Split  (** each on its own, the first panned to one side of the part's pan, the second to the other *)

type structure = {
  first_pcm : bool;  (** the first partial of the pair plays a PCM wave *)
  second_pcm : bool;
  mix : mix;
}

val structure : int -> structure
(** Structure 0-12 (the manual's 1-13); a larger number reads as 12. *)

type wg = {
  coarse : int;  (** 0-96, semitones; 36 adds nothing *)
  fine : int;  (** 0-100, cents; 50 adds nothing *)
  pitch_keyfollow : int;  (** 0-16, an index of {!Midi_mt32_tables.pitch_keyfollow} *)
  bender : bool;
  waveform : int;  (** 0-3: bit 0 sawtooth; for a PCM partial, above 1 the second bank *)
  pcm_wave : int;  (** 0-127 *)
  pulse_width : int;  (** 0-100 *)
  pulse_velocity : int;  (** 0-14, 7 adds nothing *)
}

type pitch_env = {
  depth : int;  (** 0-10 *)
  velocity : int;  (** 0-3 *)
  time_keyfollow : int;  (** 0-4 *)
  times : int array;  (** 4 times, 0-100 *)
  levels : int array;  (** 5 levels, 0-100, 50 adds nothing *)
}

type pitch_lfo = { rate : int; lfo_depth : int; modulation : int }  (** each 0-100 *)

type tvf = {
  cutoff : int;  (** 0-100 *)
  resonance : int;  (** 0-30 *)
  keyfollow : int;  (** 0-16, an index of {!Midi_mt32_tables.cutoff_keyfollow} *)
  bias_point : int;  (** 0-127 *)
  bias_level : int;  (** 0-14 *)
  env_depth : int;  (** 0-100 *)
  env_velocity : int;  (** 0-100 *)
  depth_keyfollow : int;  (** 0-4 *)
  time_keyfollow : int;  (** 0-4 *)
  tvf_times : int array;  (** 5 times, 0-100 *)
  tvf_levels : int array;  (** 4 levels, 0-100 *)
}

type tva = {
  level : int;  (** 0-100 *)
  tva_velocity : int;  (** 0-100 *)
  bias_point1 : int;  (** 0-127 *)
  bias_level1 : int;  (** 0-12 *)
  bias_point2 : int;
  bias_level2 : int;
  tva_time_keyfollow : int;  (** 0-4 *)
  time_velocity : int;  (** 0-4 *)
  tva_times : int array;  (** 5 times, 0-100 *)
  tva_levels : int array;  (** 4 levels, 0-100 *)
}

type partial = { wg : wg; pitch_env : pitch_env; pitch_lfo : pitch_lfo; tvf : tvf; tva : tva }

type t = {
  name : string;  (** 10 bytes as stored *)
  pairs : structure * structure;  (** partials 1 and 2, partials 3 and 4 *)
  plays : bool array;  (** 4: which partials sound *)
  sustains : bool;  (** the envelope mode: normal, not "no sustain" *)
  partials : partial array;  (** 4 *)
}

val size : int
(** 246: 14 common bytes and 58 for each partial. *)

val partial_size : int
(** 58. *)

val parse : string -> int -> t
(** The timbre of {!size} bytes at an offset of the string. Raises
    [Invalid_argument] when the string is too short. *)
