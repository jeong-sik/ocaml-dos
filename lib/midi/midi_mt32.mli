(** The MT-32 as a MIDI device (RFC 0009 「MT-32: LA 합성」): MIDI
    events in, a stereo pair out at any sample rate, from
    {!Midi_mt32_parts} running at the chip's 32000 samples a second.

    {b Events} wait in a queue of at most 1023, as Munt's; an event that
    finds it full is dropped and counted ({!overflowed}). Before each
    chip sample the next one plays, so a burst of events plays one a
    chip sample (Munt Synth.cpp:2450-2480). While a note is being cut to
    make room ({!Midi_mt32_parts.aborting}) no event plays. The message
    that started the cut then plays again from the part that had no
    room: the channel's parts before it do not hear it twice
    (Synth.cpp:1193-1210).

    {b Channels.} A channel message goes to every part that the system
    area assigns to its channel, in part order
    ({!Midi_mt32_memory.parts_of_channel}), and to none if no part has
    it. Note-off, note-on, controllers, program change and pitch bend
    act; key and channel pressure do nothing, as on the device. A system
    exclusive message goes to {!Midi_mt32_parts.sysex}.

    {b Output.} A chip sample is the partials' sum doubled: the LA32's
    output reaches the DAC one bit up. The real units wrap a sum that
    overflows; this is Munt's NICE mode, which does not
    (Synth.cpp:2583-2588). Chip samples lie on a grid from time 0: the
    output sample that is the [m]th since time 0 lies at chip sample
    [m * 32000 / rate], on the straight line between the two chip
    samples around it, rounded, halves up. The values are not clipped:
    {!Midi_synth} clips once, at the output rate. *)

type t

val chip_rate : int
(** 32000. *)

val create : rate:int -> tick:int -> ?settings:Midi_mt32_settings.t -> Midi_mt32_rom.t -> t
(** Silent, nothing queued, from [settings] ({!Midi_mt32_parts.create});
    the first output sample is the [tick]th since time 0. Devices made
    at different ticks put their chip samples on the same grid, so the
    same events before the same output samples give the same samples.
    Raises [Invalid_argument] unless [rate] is positive and [tick] is
    not negative. *)

val settings : t -> Midi_mt32_settings.t
(** What the events played so far left behind; a queued event has not
    yet. *)

val event : t -> Midi_parser.event -> unit
(** Queues one event. *)

val render : t -> unit
(** The next output sample: makes the chip samples it needs. An event
    queued before it plays before the first chip sample made for it or
    later: at 32000 before this sample's own, above 32000 a sample or
    more later when this sample needs no new chip sample or events wait
    ahead of it. Raises
    [Invalid_argument] as {!Midi_mt32_parts.note_on} does for a wave a
    test ROM lacks; that event is dropped. *)

val left : t -> int
val right : t -> int
(** The last output sample; 0 before the first. *)

val dropped_bytes : t -> int
(** System exclusive data bytes that fell on the display area or on no
    area ({!Midi_mt32_memory.Written}). *)

val overflowed : t -> int
(** Events dropped because the queue was full. *)

val notes : t -> part:int -> (int * Midi_mt32_voices.state * int list) list
(** {!Midi_mt32_parts.notes}. *)
