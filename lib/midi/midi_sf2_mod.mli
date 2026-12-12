(** SoundFont 2 modulators (8.2-8.4, 9.5): a controller, mapped onto 0..1
    or -1..1 by its curve, times a second one, times an amount, added to a
    generator.

    {b Kept.} Sources: no controller (1), note-on velocity and key number,
    key and channel pressure, pitch wheel, pitch wheel sensitivity, and
    the MIDI controllers the specification allows. Curves: linear,
    concave, convex, switch. Transforms: linear and absolute value.

    {b Dropped}, as 8.2.1 and 8.2.4 ask for an unknown or illegal value:
    a reserved source, a controller that is a MIDI function (0, 6, 32,
    38, 98-101, 120-127) or the low half of another (33-63), a source
    type past 3 (switch), an unknown transform, a destination past the
    generators.
    Linked modulators (source 127, destination bit 15) are dropped too:
    this synthesizer does not chain modulators (RFC 0009).

    {b Defaults} (8.4): velocity and CC7 and CC11 to attenuation, velocity
    to filter cutoff, channel pressure and CC1 to vibrato depth, CC10 to
    pan. The specification's own typos are read as their text says: CC7's
    source is 0587h, CC10 goes to pan. CC91 and CC93 go to the effects
    sends, which this synthesizer does not make, so they are not here.
    The pitch wheel's default (8.4.10) has no generator to go to; the
    voice adds the channel's bend in cents directly, a semitone per RPN 0
    step, where 8.4.10's arithmetic would give 127/128 of one. *)

type t

val of_file : Midi_sf2.modulator -> t option
(** [None] for a modulator 8.2 says to drop, or a linked one. *)

val dest : t -> int

val varies : t -> bool
(** Whether the modulator's value can change while a note sounds: a
    source of either input other than no controller, note-on velocity
    and key number. *)

val defaults : t list

val instrument_list : global:Midi_sf2.modulator list -> local:Midi_sf2.modulator list -> t list
(** The modulators of an instrument zone: the defaults, then the global
    zone's, then the local zone's; one identical to an earlier one (same
    source, destination, amount source and transform) replaces it (9.5).
    Within one zone {!Midi_sf2} has already kept one of each (7.4, 7.8).
    Linear in the modulators' number. *)

val preset_list : t list -> global:Midi_sf2.modulator list -> local:Midi_sf2.modulator list -> t list
(** An instrument zone's list with a preset zone's modulators on top: the
    local zone's replace the global zone's identical ones, and each then
    adds its amount to an identical instrument modulator or joins the
    list (9.5). *)

val value_q8 : t -> velocity:int -> key:int -> Midi_channel.t -> int
(** What the modulator adds to its generator now, in 1/256 of the
    generator's unit. *)
