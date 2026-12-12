(** The MT-32's nine parts (RFC 0009 「MT-32: LA 합성」): what a MIDI
    message does to one part, played on {!Midi_mt32_voices} at the
    chip's 32000 samples a second. Parts 0-7 are the melodic parts, 8 is
    the rhythm part. Which parts a MIDI channel plays and when a message
    may be played (not while {!aborting}) are the device's to decide.
    Munt Part.cpp and Synth.cpp:1225-1320 describe it.

    {b Keys.} A melodic part adds its key shift (0-48, 24 adds nothing)
    and folds the key by octaves into 12-108. The rhythm part plays MIDI
    keys 24-108, each with its own timbre, level and pan from the rhythm
    setup; a key whose timbre is 127 or past the ROM's rhythm timbres is
    silent. The setup's timbres 70 and 71 (rhythm bank 6 and 7) first
    release the first sounding note of timbre 71, then play on key 1
    and key 0, so that either cuts 71 short (Munt Part.cpp:420-428; Munt notes that
    for 71 the MT-32 does not, only later models do).

    {b Controllers} (Synth.cpp:1241-1300): 1 modulation; 6 data entry
    sets the bender range (at most 24) once RPN 0 is chosen with 100
    and 101 and no NRPN with 98 or 99 since; 7 volume (x 100 / 127,
    written into the patch temp); 10 pan (x 8 / 68, written into the
    patch temp, which the rhythm keys do not read); 11 expression
    (x 100 / 127); 64 hold pedal (64 and above press it); 121 resets
    modulation, expression, bend and the pedal; 123 all notes off;
    124-127 lift the pedal and all notes off. Others do nothing, 120
    (all sound off) included. *)

type t

val create : Midi_mt32_rom.t -> t
(** The device at power-on, silent. *)

val memory : t -> Midi_mt32_memory.t

val note_on : t -> part:int -> key:int -> velocity:int -> unit
(** [velocity] 1-127. A PCM partial names one of 128 waves, or of 256
    on a ROM that has them; a ROM with fewer (only a test ROM) raises
    [Invalid_argument] for a number past its waves, before anything
    changes. *)

val note_off : t -> part:int -> key:int -> unit

val control : t -> part:int -> controller:int -> value:int -> unit

val program : t -> part:int -> int -> unit
(** Program 0-127. The part takes its patch and timbre afresh, lifts
    the pedal and releases its notes. The rhythm part has no program. *)

val bend : t -> part:int -> int -> unit
(** 0-16383, 8192 the centre: (value - 8192) x range x 683 / 2^14 in
    1/4096 octave, the range in semitones the patch's bender range now
    (Part.cpp:133, 244). *)

val sysex : t -> string -> Midi_mt32_memory.outcome
(** {!Midi_mt32_memory.sysex}, then what the device does about it: a
    part whose timbre was reloaded lifts its pedal and releases its
    notes; a part whose MIDI channel was touched releases its notes and
    resets its controllers as 121 does; All Reset stops every partial
    at once and resets every part's controllers and RPN. *)

val aborting : t -> bool
(** {!Midi_mt32_voices.aborting}: a note-on is waiting to be played
    again. *)

val next : t -> unit
(** One sample at 32000 Hz. *)

val left : t -> int
val right : t -> int
(** {!Midi_mt32_voices.left} and {!Midi_mt32_voices.right}. *)

val sounding : t -> int

val notes : t -> part:int -> (int * Midi_mt32_voices.state * int list) list
(** {!Midi_mt32_voices.notes}. A melodic note's key is the shifted key. *)
