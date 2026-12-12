(** The device's 32 partials and the notes that hold them (RFC 0009
    「MT-32: LA 합성」). Munt Poly.cpp, PartialManager.cpp and
    Part.cpp:462-660 describe it.

    {b Notes.} A note of part 0-8 (8 is the rhythm part) holds one to
    four partials. It is playing, held by the pedal, or releasing; it
    ends when its last partial stops sounding. Each part keeps its notes
    in order; a note goes to the end, or to the front under assign mode
    1 and 3.

    {b Free partials.} A stopped partial goes on top of a stack and a
    note takes partials from the top, so at power-on partial 0 goes
    first. Which partial a note gets changes its sign in the mix
    ({!Midi_mt32_partial.start}).

    {b Taking partials.} A note-on that finds too few free partials
    cuts one note short to make room, by the rules of the later ROMs
    (Munt PartialManager.cpp:233-300, "newGenNoteCancellation"); while
    that note falls ({!aborting}) the device waits and plays the note-on
    again afterwards. In order, it cuts:

    + the first releasing note of a part, from part 7 down to part 0,
      that holds more partials than the system area reserves for it;
    + if the note's own part would then go past its reserve: nothing
      under assign mode 1 and 3, else the first held note, or failing
      that the first note, of a part over its reserve, from part 7 down
      to its own part (the rhythm part counts as below part 0); the note
      is dropped if it alone needs more than the reserve;
    + otherwise the first held, or failing that the first, note of a
      part over its reserve, from part 7 down to the rhythm part;
    + last, the first held, or failing that the first, note of its own
      part.

    If none of these cuts anything the note is dropped. Under assign
    mode 0 and 1 a note-on first cuts the first note of its part on the
    same key. The earlier ROMs take partials by other rules (Munt
    PartialManager.cpp:185-231); RFC 0009 decision 6 keeps one way. *)

type t

val partial_count : int
(** 32. *)

val create : Midi_mt32_memory.t -> t
(** Silent; the system area of the memory gives the reserves. *)

(** What a started partial is to the other of its pair. *)
type role =
  | Alone
  | Ring_first of { mixed : bool }
      (** It plays the ring modulation of both, and itself too when
          [mixed]; the second partial sounds only through it. *)
  | Ring_second

val play :
  t ->
  part:int ->
  key:int ->
  sustains:bool ->
  assign_mode:int ->
  plays:bool array ->
  (int -> index:int -> Midi_mt32_partial.t * role) ->
  unit
(** A note-on: frees partials as above, then starts a note of the four
    timbre partials that [plays] marks, each with the callback (timbre
    partial 0-3, the partial it got). A ring pair is joined only when
    both its partials play. [key] is what note-off matches. Does nothing
    while {!aborting}. *)

val aborting : t -> bool
(** A note is falling to make room for a note-on that has not played. *)

val note_off : t -> part:int -> key:int -> pedal:bool -> unit
(** The first note of the part on [key] that sustains and is not
    already releasing, or held when [pedal], goes to its release; with
    [pedal] a playing note is held instead. A note on key 0, which only
    the rhythm part uses, goes to its release whether it sustains or
    not and whatever [pedal] (Part.cpp:594-608). *)

val all_notes_off : t -> part:int -> pedal:bool -> unit
(** {!note_off} on every sustaining note of the part. *)

val release_held : t -> part:int -> unit
(** Every held note of the part goes to its release. *)

val all_sound_off : t -> part:int -> unit
(** Every note of the part goes to its release. *)

val stop_all : t -> unit
(** Every partial stops at once, partial 0 first. *)

val next : t -> unit
(** Moves every sounding partial one sample on and mixes them, partial
    0 first: {!left} and {!right} are the sums of the partials' shares,
    not clipped. *)

val left : t -> int
val right : t -> int

val sounding : t -> int
(** Partials in use. *)

type state = Playing | Held | Releasing

val notes : t -> part:int -> (int * state * int list) list
(** The part's notes in order: each one's key, state and partials. *)
