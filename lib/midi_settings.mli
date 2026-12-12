(** What the bytes a machine sends to its MIDI device leave behind
    (RFC 0009 「스냅숏」): the parser's place in the byte stream and the
    device's settings, never the notes. The machine keeps one with sound
    on or off and saves it; a sound module ({!Midi_synth}) starts from a
    copy. *)

type kind =
  | General_midi
  | Mt32 of Midi_mt32_profile.t
      (** an MT-32, with the tables its control ROM gives the memory *)

type device =
  | Gm of Midi_gm_settings.t
  | La of Midi_mt32_settings.t

type t

val create : kind -> t
(** Power-on. *)

val assemble : Midi_parser.t -> device -> t
(** These, shared, not copied: what a sound module holds, seen as
    settings. *)

val kind : t -> kind
val equal_kind : kind -> kind -> bool
val parser : t -> Midi_parser.t
val device : t -> device

val byte : t -> int -> unit
(** One byte, 0-255: what it completes is applied at once, to every
    part its channel plays on an MT-32. *)

val copy : t -> t

val save : Midi_state_io.sink -> t -> unit
val load : Midi_state_io.source -> t
(** What {!save} wrote; anything the settings could not hold is
    refused. *)
