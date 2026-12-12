(** One SoundFont 2 voice: a sample played at a pitch through the filter
    and the volume envelope (9.1), for one zone of one note.

    The voice works in blocks of {!block} samples. At each block's start
    it moves its envelopes and LFOs on and sets the pitch and the filter
    from them. The gain moves straight across the block from the volume
    envelope's value at the last block's start to its value now, so a
    fast envelope does not click and the sound follows the envelope one
    block late (16 samples, 0.3 ms at 49716 Hz).

    The filter ({!Midi_svf}) runs for the whole note when the zone asks
    for it at the note's start: a cutoff below 13500 cents or one that
    moves, a resonance above 0, or a modulator from a controller, the
    wheel or pressure to any of them. Otherwise it never runs: a filter
    switched in or out mid-note would jump.

    The sample is read with four-point Catmull-Rom interpolation at 1/256
    of a point. In a loop the points past the loop end are read from the
    loop start (6.3: the end point is the start point). *)

type t

val block : int
(** 16 samples. *)

val create : Midi_sf2.t -> rate:int -> t
(** A voice of a bank, making [rate] samples a second; not sounding. *)

val active : t -> bool
val channel : t -> int
val key : t -> int
(** The key that started it, before a [keynum] generator. *)

val order : t -> int
(** The note's number in the device's count of note-ons: smaller is older. *)

val exclusive_class : t -> int
val releasing : t -> bool
val held_by_pedal : t -> bool

val loudness : t -> int
(** The gain now, Q30. *)

type start = {
  sample : Midi_sf2.sample;
  gens : int array;  (** the zone's summed generators (9.4) *)
  mods : Midi_sf2_mod.t list;
  channel : int;
  key : int;
  velocity : int;
  order : int;
}

val start : t -> start -> Midi_channel.t -> unit
(** Starts the voice. A zone whose sample range is empty stays silent. *)

val update : t -> Midi_channel.t -> unit
(** The channel's controllers, pressure or bend moved: the modulators and
    the bend are read again. *)

val release : t -> unit
(** Key off. *)

val hold : t -> unit
(** Key off while the sustain pedal is down: the voice sounds on until
    {!release}. *)

val stop_fast : t -> unit
(** Release in the shortest time the specification has (1 ms): an
    exclusive class cut. *)

val silence : t -> unit
(** Stops at once (all sound off). *)

val render : t -> left:int ref -> right:int ref -> unit
(** Adds the voice's next sample to [left] and [right]. *)
