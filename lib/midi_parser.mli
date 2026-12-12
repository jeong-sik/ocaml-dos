(** MIDI bytes as messages (MIDI 1.0 Detailed Specification).

    {b Channel messages} 80h-EFh take two data bytes (8n note off, 9n note
    on, An key pressure, Bn control change, En pitch bend) or one (Cn
    program change, Dn channel pressure). A note on of velocity 0 is a note
    off.

    {b Running status.} The last channel status byte is remembered: data
    bytes that arrive without a status byte of their own are read under it.
    A system exclusive or system common message (F0h-F7h) forgets it. Data
    bytes while nothing is remembered are dropped.

    {b Real time} bytes (F8h-FFh) may come between any two bytes. They are
    dropped where they stand and change nothing, not the running status and
    not a system exclusive message in progress. FFh (system reset) is
    dropped too.

    {b System exclusive} runs from F0h to F7h and is passed on only when
    F7h ends it. Any other status byte that is not real time cuts it off:
    the message is dropped and counted ({!dropped_sysex}), and the status
    byte starts its own message. A message longer than {!sysex_limit}
    bytes is dropped and counted too.

    {b System common} messages F1h-F6h and an F7h that ends nothing are
    dropped. They cancel running status, so the data bytes of F1h-F3h
    find nothing remembered and are dropped with them. *)

type event =
  | Note_off of { channel : int; key : int; velocity : int }
  | Note_on of { channel : int; key : int; velocity : int }
      (** [velocity] is 1-127. *)
  | Key_pressure of { channel : int; key : int; pressure : int }
  | Control of { channel : int; controller : int; value : int }
  | Program of { channel : int; program : int }
  | Channel_pressure of { channel : int; pressure : int }
  | Pitch_bend of { channel : int; value : int }
      (** 0-16383; 8192 is the centre. *)
  | Sysex of string
      (** The bytes between F0h and F7h, both excluded. *)
(** [channel] is 0-15 (MIDI channel 1-16); every data value is 0-127
    unless stated. *)

type t

val sysex_limit : int
(** 65536 bytes. *)

val create : unit -> t
(** Nothing remembered, no message in progress. *)

val feed : t -> int -> event option
(** One byte; the message it completes, if any. Raises [Invalid_argument]
    unless the byte is 0-255. *)

val dropped_sysex : t -> int
(** How many system exclusive messages were dropped so far: too long, or
    cut off before F7h. *)

val copy : t -> t

val save : Midi_state_io.sink -> t -> unit
(** What the next bytes are read under: the running status, a first
    data byte waiting for its second, a system exclusive message in
    progress, and {!dropped_sysex}. *)

val load : Midi_state_io.source -> t
(** What {!save} wrote. A first data byte under no two-byte status, a
    system exclusive message past {!sysex_limit} or with a byte of 80h
    or more, or running status inside one, is refused. *)
