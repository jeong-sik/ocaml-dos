(** What an MT-32 control ROM fixes about the device's memory (RFC 0009
    「스냅숏」): the largest value each cell takes and the values the
    memory holds at power-on, outside the timbres. {!Midi_mt32_memory}
    needs nothing else of the ROM to follow what SysEx and channel
    messages write, so the machine keeps its MIDI settings without the
    ROM's timbres or waves. {!Midi_mt32_rom.load} makes one from a ROM;
    a snapshot keeps it. *)

val parts : int
(** 8 melodic parts; the rhythm part comes after them. *)

val part_count : int
(** 9: parts 0-7 and the rhythm part 8. *)

val common_size : int
(** 14 bytes of a timbre come before its partials. *)

val partial_size : int
(** 58 bytes of one partial. *)

val timbre_size : int
(** 246: 14 common bytes and 4 partials of 58. *)

val padded_timbre : int
(** 256: a timbre in memory is followed by 10 bytes that cannot be
    written. *)

val rhythm_keys : int
(** 85 rhythm keys, MIDI keys 24-108. *)

val key_size : int
(** 4 bytes of a rhythm key: timbre, level, pan, reverb. *)

val patch_max_size : int
(** 16: a part's patch temp. *)

val system_max_size : int
(** 23: the system area. *)

type t = private {
  rhythm_setup : string;  (** {!rhythm_keys} × {!key_size} bytes *)
  reserve : string;  (** the partials kept for parts 1-8 and rhythm, 9 bytes *)
  pan : string;  (** power-on pan of parts 1-8 and rhythm, 9 bytes *)
  programs : string;  (** power-on program of parts 1-8, 8 bytes, each 0-127 *)
  rhythm_max : string;  (** {!key_size} bytes *)
  patch_max : string;  (** {!patch_max_size} bytes; cell 0 at most 3, cell 1 at most 63 *)
  system_max : string;  (** {!system_max_size} bytes *)
  timbre_max : string;  (** {!common_size} bytes of the common part, then {!partial_size} of a partial *)
}

type error =
  | Length of { table : string; length : int; expected : int }
  | Program_outside of { part : int; program : int }  (** a power-on program above 127 *)
  | Patch_maximum of { cell : int; value : int }
      (** the patch maxima let a timbre group above 3 or a timbre number
          above 63, which would name no timbre *)

val make :
  rhythm_setup:string ->
  reserve:string ->
  pan:string ->
  programs:string ->
  rhythm_max:string ->
  patch_max:string ->
  system_max:string ->
  timbre_max:string ->
  (t, error) result

val error_message : error -> string

val equal : t -> t -> bool

val timbre_cell_max : t -> int -> int
(** The maximum of byte 0-255 of a padded timbre: the common maxima, the
    partial maxima four times, then 0 for the padding. *)

val save : Midi_state_io.sink -> t -> unit
val load : Midi_state_io.source -> t
(** What {!save} wrote, refused as {!make} refuses. *)
