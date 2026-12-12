(** The MT-32's memory and the SysEx that writes it (RFC 0009 「MT-32: LA
    합성」).

    One byte array per area of the address map, as long as the device's:

    {v
    03 00 00  patch temp     16 bytes x 9 (parts 1-8, rhythm)
    03 01 10  rhythm setup    4 bytes x 85 (keys 24-108)
    04 00 00  timbre temp   246 bytes x 8
    05 00 00  patch memory    8 bytes x 128
    08 00 00  timbre memory 256 bytes x 64 (246 and 10 that cannot be written)
    10 00 00  system         23 bytes
    20 00 00  display        (not kept)
    7F 00 00  all reset
    v}

    An address is three 7-bit bytes, so 03 01 10 lies 144 bytes after
    03 00 00 and a long write runs on from one area into the next. The
    synthesiser (stage 5) reads the parameters of a note from these
    arrays when the note starts.

    {b Without the ROM.} Only a {!Midi_mt32_profile} of the control ROM
    is needed: its maxima and power-on values. Timbre banks A, B and
    rhythm are the ROM's and never change, so a timbre temp copied from
    one of them keeps the timbre's number, and the bytes are taken from
    the ROM's timbres when they are read ([rom_timbres], the 256 padded
    timbres in bank order). Bank M is kept here. The machine follows
    the memory this way with sound off and saves it (RFC 0009
    「스냅숏」); the sound reads it with the ROM.

    Behaviour follows Munt (mt32emu/src, f5b968c): [Synth.cpp:1340-1416]
    the message checks, [Synth.cpp:1524-1646] addresses and parts,
    [Synth.cpp:1741-1960] what a write to each area does,
    [Synth.cpp:2037-2105] channel assignment and reset,
    [Synth.cpp:866-943] the power-on state, [MemoryRegion.h] the areas
    and [Synth.cpp:2864-2900] the maxima. Nothing here was checked
    against a real device. *)

type change =
  | Timbre_reloaded of int
      (** Part 0-7 took its timbre afresh into timbre temp. The device
          then lifts the hold pedal and silences the part. *)
  | Assignment_touched of int
      (** A write touched part 0-8's MIDI channel. The device silences
          the part and resets its controllers. *)

type outcome =
  | Ignored
      (** Not a Roland MT-32 message (header 41h dev 16h), a device
          number above 10h, or too short to hold a checksum. *)
  | Bad_checksum
  | Other_command of int  (** only DT1 (12h) is acted on *)
  | Reset  (** address 7F xx xx: memory is back to its power-on state *)
  | Written of { changes : change list; dropped : int }
      (** [dropped] counts data bytes that fell on the display area or
          on no area. Bytes above a cell's maximum are lowered to it; a
          cell whose maximum is 0 keeps its value. *)

type t

val create : Midi_mt32_profile.t -> t
(** The power-on state: bank M zero, patch [i] on timbre [i], parts 1-8
    on the profile's programs, MIDI channels 2-10 for parts 1-8 and
    rhythm. *)

val copy : t -> t

val save : Midi_state_io.sink -> t -> unit
(** The profile, then every area as it is now. *)

val load : Midi_state_io.source -> t
(** What {!save} wrote. An area of another size, a byte above what the
    memory could hold there (the larger of its maximum and its power-on
    value, or what a program change or a controller writes), a timbre
    temp naming bank M, or a timbre temp byte taken from a ROM timbre
    its part does not name, is refused. *)

val profile : t -> Midi_mt32_profile.t

val sysex : t -> string -> outcome
(** A message as {!Midi_parser.Sysex} gives it: the 7-bit bytes between
    F0h and F7h. A byte of 80h or more is not MIDI data; such a message
    is {!Ignored}. The checksum makes the address, the data and itself sum to
    a multiple of 128. Device number 10h writes the address as given.
    Device 00h-0Fh is MIDI channel 1-16 and writes for each part on
    that channel: 00 xx xx goes to that part's patch temp, 02 xx xx to
    its timbre temp, 01 xx xx to rhythm setup. A channel with no part
    writes at part 1's place, as does the rhythm part (Munt does both;
    unchecked on a device).

    Munt also writes DAT (42h), the data command of the handshake
    protocol, as DT1. This module leaves it: a handshake needs answers
    and this machine has no MIDI IN. *)

val program : t -> part:int -> int -> change list
(** Program change on part 0-7: patch memory [program] (0-127) becomes
    the part's patch, and its timbre is copied into timbre temp. The
    rhythm part (8) has no program and gives [[]] for any number. On
    parts 0-7 a program outside 0-127 raises [Invalid_argument], and so
    does a part outside 0-8. *)

val reset : t -> unit
(** Back to the power-on state, as an All Reset message does. *)

val peek : t -> rom_timbres:string -> int -> int option
(** The byte at an address written as [0xAABBCC] (three 7-bit bytes);
    [None] outside every kept area. *)

val parts_of_channel : t -> int -> int list
(** The parts 0-8 that MIDI channel 0-15 plays, from the system area's
    channel assignment (value 16 is off). One channel can play several
    parts. *)

type patch = {
  key_shift : int;  (** 0-48; 24 plays the key as it comes *)
  fine_tune : int;  (** 0-100 for -50 to +50 cents *)
  bender_range : int;  (** 0-24 semitones *)
  assign_mode : int;  (** 0-3, the manual's poly 1-4 *)
  level : int;  (** 0-100 *)
  pan : int;  (** 0-14, right to left *)
}

val part_count : int
(** 9: parts 0-7 play melodies, part 8 is the rhythm part. *)

val rhythm_part : int
(** 8. *)

val bank_m : int
(** 128: timbre 128 + n is bank M's timbre n, or for n of 64 and up the
    rhythm bank's timbre n - 64, as {!timbre} numbers them. *)

val patch : t -> part:int -> patch
(** The patch temp of part 0-8 as it is now. *)

type drum = {
  drum_timbre : int;  (** 0-63 bank M, 64 on the rhythm bank, 127 none *)
  drum_level : int;  (** 0-100 *)
  drum_pan : int;  (** 0-14, right to left *)
}

val drum : t -> key:int -> drum option
(** The rhythm setup of MIDI key 24-108; [None] for any other key. *)

val timbre_temp : t -> part:int -> rom_timbres:string -> string
(** The {!Midi_mt32_profile.timbre_size} bytes of part 0-7's timbre. *)

val timbre : t -> int -> rom_timbres:string -> string
(** The {!Midi_mt32_profile.timbre_size} bytes of timbre 0-255: bank A
    0-63, B 64-127, M 128-191, rhythm 192-255. Bank M holds what SysEx
    wrote. *)

val master_volume : t -> int
(** 0-100. *)

val reserve : t -> part:int -> int
(** The partials kept for part 0-8 (the rhythm part is 8), 0-32. *)

type setting = Bender_range | Level | Pan

val set : t -> part:int -> setting -> int -> unit
(** What a MIDI message writes into part 0-8's patch temp: data entry
    the bender range (0-24), volume the level (0-100), pan the pan
    (0-14). [Invalid_argument] outside those ranges. *)

val master_tune : t -> int
(** The master tune in 1/4096 octave. A write to the system area's
    master tune sets ((v - 64) x 171) / 64, rounded down. Power-on and
    reset leave it 0 (440 Hz) although the cell says 4Ah: Munt
    (Synth.cpp:2107-2112) reports the device's reset does not apply it
    on any ROM. *)
