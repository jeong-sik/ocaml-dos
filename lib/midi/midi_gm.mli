(** A General MIDI sound module playing a SoundFont 2 bank (RFC 0009
    「GM: SF2 재생」).

    {b Presets.} Channel 10 plays bank 128, the SoundFont percussion bank;
    the other channels play the bank CC0 chose. A program missing from
    that bank falls back to bank 0's (melodic channels) or bank 128's
    program 0 (channel 10); with neither, the note is silent.

    {b Notes.} A note on plays one voice for every preset zone and
    instrument zone whose key and velocity ranges hold the note (7.3, 7.7),
    in file order, at most {!voices} of them; it looks at no more than
    {!pairs_per_note} zone pairs. With a zone's modulators bounded too
    ({!Midi_sf2.mods_per_zone}), a note on and a controller message do
    bounded work whatever the bank.
    The same key on the same channel releases the voices it had first. A
    voice with an exclusive class cuts, within 1 ms, the other voices of
    its channel with that class (8.1.2: 57). A note off releases the key's
    voices; with the sustain pedal down they sound on until the pedal
    comes up.

    {b Controllers.} {!Midi_channel} keeps them; every voice of the
    channel reads its modulators again when one moves. CC120 silences the
    channel at once; CC123 and the channel mode messages (CC124-127)
    release its notes as note offs would.

    {b System exclusive.} GM System On (F0 7E dev 09 01 F7) returns every
    channel to power-on and silences every voice. Master volume (F0 7F dev
    04 01 lsb msb F7) scales the output. Anything else is dropped.

    {b Voices.} {!voices} at most. A note that finds none free takes the
    quietest released voice, else the oldest. *)

type t

val voices : int
(** 64. *)

val pairs_per_note : int
(** 65536. *)

val create : rate:int -> ?settings:Midi_gm_settings.t -> Midi_sf2.t -> t
(** [rate] samples a second, silent, from [settings] (taken over, not
    copied; power-on if none); [Invalid_argument] unless [rate] is above
    0. *)

val settings : t -> Midi_gm_settings.t
(** What the messages so far left behind. *)

val event : t -> Midi_parser.event -> unit

val render : t -> unit
(** Makes the next sample. *)

val left : t -> int
val right : t -> int
(** The last sample, before any clipping. *)

val sounding : t -> int
(** Voices sounding now. *)

val playing : t -> (int * int) list
(** The channel and key of every voice sounding now, a pair per voice. *)
