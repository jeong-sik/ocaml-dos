(** What MIDI messages leave behind in an MT-32 (RFC 0009 「MT-32: LA
    합성」, 「스냅숏」): its memory ({!Midi_mt32_memory}) and, for each of
    the nine parts, the controllers that are not in memory. Notes leave
    nothing. The parts that play ({!Midi_mt32_parts}) read these and do
    the {!action}s a message asks of the sounding notes; the machine
    keeps a copy of its own with sound off and drops the actions.

    {b Controllers} (Munt Synth.cpp:1241-1300, Part.cpp:89-150): 1
    modulation; 6 data entry sets the bender range (at most 24) once RPN
    0 is chosen with 100 and 101 and no NRPN with 98 or 99 since; 7
    volume (x 100 / 127, written into the patch temp); 10 pan (x 8 / 68,
    written into the patch temp); 11 expression (x 100 / 127); 64 hold
    pedal (64 and above press it); 121 resets modulation, expression,
    bend and the pedal; 123 all notes off; 124-127 lift the pedal and
    all notes off. Others do nothing, 120 (all sound off) included. *)

type controls = {
  mutable volume : int;  (** 0-100: the patch temp's level *)
  mutable expression : int;  (** 0-100 *)
  mutable modulation : int;  (** 0-127 *)
  mutable bend : int;  (** a pitch offset in 1/4096 octave *)
}
(** A part's controllers as its notes read them while they sound. *)

type system = {
  mutable master_volume : int;  (** 0-100 *)
  mutable master_tune : int;  (** a pitch offset in 1/4096 octave *)
}
(** The memory's system area as the notes read it. *)

type action =
  | Release_held of int  (** the part's hold pedal came up: the notes it held end *)
  | Notes_off of { part : int; pedal : bool }
      (** all notes off on the part; with [pedal] down they are held *)
  | Sound_off of int  (** the part's notes stop at once *)
  | Stop_all  (** every partial stops at once *)

type t

val create : Midi_mt32_profile.t -> t
(** Power-on. *)

val copy : t -> t

val memory : t -> Midi_mt32_memory.t
val controls : t -> part:int -> controls
val system : t -> system

val control : t -> part:int -> controller:int -> value:int -> action list
(** A control change on part 0-8. *)

val program : t -> part:int -> int -> action list
(** Program 0-127: {!Midi_mt32_memory.program}; the part lifts its
    pedal without releasing and its notes stop. The rhythm part has no
    program. *)

val bend : t -> part:int -> int -> unit
(** 0-16383, 8192 the centre: (value - 8192) x range x 683 / 2^14 in
    1/4096 octave, the range in semitones the patch's bender range now
    (Part.cpp:133, 244). *)

val sysex : t -> string -> Midi_mt32_memory.outcome * action list
(** {!Midi_mt32_memory.sysex}, then: a part whose timbre was reloaded
    lifts its pedal without releasing and its notes stop; a part whose
    MIDI channel was touched stops its notes and resets its controllers
    as 121 does; All Reset stops every partial and resets every part's
    controllers and RPN. *)

val event : t -> Midi_parser.event -> unit
(** A message for every part its channel plays, the actions dropped:
    the settings the machine keeps. *)

val pedal : t -> part:int -> bool

val save : Midi_state_io.sink -> t -> unit
(** The memory, then each part's controllers. *)

val load : Midi_state_io.source -> t
(** What {!save} wrote; a value outside its range is refused. *)
