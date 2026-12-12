(** What MIDI messages leave behind in a General MIDI module (RFC 0009
    「GM: SF2 재생」, 「스냅숏」): the sixteen channels' settings and the
    master volume. Notes leave nothing. The module that plays
    ({!Midi_gm}) reads these; the machine keeps a copy of its own with
    sound off.

    {b System exclusive.} GM System On (F0 7E dev 09 01 F7) returns
    every channel to power-on and the master volume to full. Master
    volume (F0 7F dev 04 01 lsb msb F7) sets it. Anything else changes
    nothing. *)

type t

val channels : int
(** 16. *)

val full_volume : int
(** 16383: the master volume at power-on. *)

val create : unit -> t
(** Power-on. *)

val copy : t -> t

val channel : t -> int -> Midi_channel.t
(** Channel 0-15. *)

val master_volume : t -> int
(** 0-16383. *)

val event : t -> Midi_parser.event -> bool
(** What the message sets; [true] when it was a GM System On. *)

val save : Midi_state_io.sink -> t -> unit
val load : Midi_state_io.source -> t
