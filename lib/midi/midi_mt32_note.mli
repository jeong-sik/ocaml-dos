(** What the envelopes of one partial read (RFC 0009 「MT-32: LA 합성」):
    the note, its timbre's partial, and the part and device settings
    that change while it sounds.

    A note keeps a copy of its partial's parameters from its note-on;
    Munt reads them live from the timbre memory, so an edit of a
    sounding timbre changes the sound there and not here. *)

type system = Midi_mt32_settings.system = {
  mutable master_volume : int;  (** 0-100 *)
  mutable master_tune : int;  (** a pitch offset in 1/4096 octave *)
}

type part = Midi_mt32_settings.controls = {
  mutable volume : int;  (** 0-100 *)
  mutable expression : int;  (** 0-100 *)
  mutable modulation : int;  (** 0-127 *)
  mutable bend : int;  (** a pitch offset in 1/4096 octave *)
}

type t = {
  key : int;
      (** 12-108, after the part's key shift; on the rhythm part the
          MIDI key 24-108, or 0 and 1 for the setup's timbres 71 and 70 *)
  velocity : int;  (** 1-127 *)
  sustains : bool;  (** the timbre holds its sustain level until note-off *)
  partial : Midi_mt32_timbre.partial;
  pcm : Midi_mt32_rom.wave option;  (** the wave of a PCM partial *)
  rhythm_level : int option;  (** a rhythm key's output level, 0-100 *)
  ring_slave : bool;  (** the second partial of a ring-modulated pair *)
  fine_tune : int;  (** the patch's fine tune, 0-100 for -50 to +50 cents *)
  part : part;
  system : system;
}

val middle_key : int
(** 60. *)

val key_time : keyfollow:int -> int -> int
(** What an envelope's time keyfollow (0-4) takes off its times for a
    key: (key - 60) / 2^(5 - keyfollow), rounded down; 0 for keyfollow 0. *)

val bias_distance : point:int -> int -> int
(** How far a key lies on the active side of a bias point (0-127): a
    point below 64 acts on the keys below key [point + 33], one from 64
    on the keys above key [point - 31]. 0 on the other side. *)
