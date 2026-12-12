(** Roland MT-32 control and PCM ROMs (RFC 0009 「MT-32: LA 합성」).

    A control ROM holds the program and its tables: the PCM wave list, the
    preset timbres, the rhythm key setup, the power-on defaults and the
    largest value each memory cell takes. Every ROM version puts these at
    other addresses, so a ROM is known by its SHA-1 and a {!known} table
    gives its {!map}. The PCM ROM holds the sampled waves.

    The layout follows Munt (mt32emu/src, f5b968c): [Synth.cpp:600-723]
    loading, PCM bit order and wave list, [Synth.cpp:723-760] timbre banks,
    [Synth.cpp:815-860] bank order, the rhythm wrap and bank M,
    [Structures.h:46-127] the timbre layout. These are facts about the
    device; no code is carried over. Nothing here was checked against a
    real ROM in this repository: the tests build ROM-shaped bytes and
    their own {!known} table. *)

type model = Mt32 | Cm32l
(** [Mt32] control ROMs pair with the 512 KB MT-32 PCM ROM; [Cm32l]
    (CM-32L, CM-32LN) with the 1 MB CM-32L PCM ROM. *)

type bank = { at : int; offset : int; compressed : bool }
(** A timbre bank: [at] holds one little-endian 16-bit word per timbre;
    the word plus [offset] is where the timbre starts in the control
    ROM. A compressed timbre leaves out its muted partials (see
    {!timbre}). *)

type rhythm_count =
  | Thirty
      (** The first MT-32s: 30 rhythm timbres. The device repeats them
          at rhythm timbres 30-59; 60-63 are silent. *)
  | Sixty_four

type map = {
  pcm_table : int;  (** 4 bytes per wave: position, length and loop, pitch low, pitch high *)
  pcm_count : int;  (** 128 on the MT-32, 256 on the CM-32L *)
  bank_a : bank;
  bank_b : bank;
  rhythm_bank : int;  (** always compressed, offset 0 *)
  rhythm_timbres : rhythm_count;
  rhythm_keys : int;  (** {!rhythm_keys} keys, 4 bytes each *)
  reserve : int;  (** partial reserve, 9 bytes *)
  pan : int;  (** power-on pan of the 8 parts and the rhythm part, 9 bytes *)
  programs : int;  (** power-on program of the 8 parts, 8 bytes *)
  rhythm_max : int;  (** largest values: 4 bytes of a rhythm key *)
  patch_max : int;  (** 16 bytes of a part's patch *)
  system_max : int;  (** 23 bytes of the system area *)
  timbre_max : int;  (** 14 bytes of a timbre's common part, then 58 of one partial *)
}
(** Addresses in the first {!control_window} bytes of a control ROM. *)

type control = { name : string; model : model; map : map }

type known = { controls : (string * control) list; pcms : (string * model) list }
(** ROMs by SHA-1 ({!Midi_sha1.digest} of the whole file). The real
    ROMs' table is {!Midi_mt32_known.roms}. *)

type rom = Control | Pcm

type table =
  | Wave_table
  | Bank_a
  | Bank_b
  | Rhythm_bank
  | Rhythm_keys
  | Reserve
  | Pan
  | Programs
  | Rhythm_max
  | Patch_max
  | System_max
  | Timbre_max

type error =
  | Unknown of { rom : rom; sha1 : string }
  | Models_differ of { control : model; pcm : model }
  | Size of { rom : rom; length : int; expected : int }
      (** A control ROM needs at least [expected] bytes, a PCM ROM
          exactly [expected]. *)
  | Table_outside of table  (** the table runs past {!control_window} *)
  | Wave_outside of int  (** that PCM wave runs past the PCM ROM *)
  | Timbre_outside of { bank : table; index : int }
  | Program_outside of { part : int; program : int }
      (** a power-on program above 127 *)
  | Patch_maximum of { cell : int; value : int }
      (** the patch maxima let a timbre group above 3 or a timbre number
          above 63 *)

val error_message : error -> string

type wave = private { address : int; length : int; looped : bool; pitch : int; tune_fixed : bool }
(** One PCM wave: [address] and [length] in 16-bit words. [pitch] is the
    16-bit word the pitch generator adds. [tune_fixed] is bit 0 of the
    length byte: the master tune moves the wave only when it is clear
    (Munt TVP.cpp:201). Only {!load} makes one, so every wave lies
    inside its PCM ROM and is at least 2048 words long. *)

type t

val load : known:known -> control:string -> pcm:string -> (t, error) result
(** Tell the ROMs by SHA-1 and decode them. Every table of the map is
    checked to lie inside the control ROM, every wave inside the PCM
    ROM and every timbre inside the control ROM, so a map number that
    points outside its ROM stops here, whatever [known] holds. A wrong
    number that still points inside the ROM is not caught; the real
    table's numbers were copied by a script ({!Midi_mt32_known}).

    Munt checks less: it goes on past a wave outside the PCM ROM and
    does not check power-on programs, patch maxima or the models'
    pairing. Two limits differ the other way: a compressed timbre may
    end on the last byte of {!control_window} (Munt refuses it,
    Synth.cpp:713; no real ROM does, as Munt reads all twelve), and a
    compressed timbre's address past it is an error where Munt wraps it
    in 16 bits (Synth.cpp:730-735; no real ROM is thought to, unchecked).
    RFC 0009 「MT-32: LA 합성」 lists these. *)

val control_window : int
(** 65536: the device reads the first 64 KB of a control ROM; the
    128 KB ROMs of version 2 keep everything used here below it. *)

val name : t -> string
val model : t -> model

val pcm_words : t -> int

val pcm_word : t -> int -> int
(** Word [i], [0 <= i < pcm_words t] (else [Invalid_argument]): 0-65535
    with its bits in order. A PCM ROM stores the bits
    of each word shuffled; with [s] the first byte and [c] the second,
    the word is, from bit 15 down: s7 c6 s6 s5 s4 s3 s2 s1 s0 c5 c4 c3 c2
    c1 c0 c7. *)

val waves : t -> int
val wave : t -> int -> wave
(** Wave [i], [0 <= i < waves t] (else [Invalid_argument]). *)

val timbre_size : int
(** 246: 14 common bytes and 4 partials of 58. *)

val padded_timbre : int
(** 256: a timbre in memory is followed by 10 bytes that cannot be
    written. *)

val timbres : t -> string
(** The 256 timbres, {!padded_timbre} bytes each: bank A 0-63, bank B
    64-127, bank M 128-191 (all zero; SysEx fills it), rhythm 192-255.
    Values above the timbre maximum are lowered to it, as the device
    does when it copies a timbre. A compressed timbre's muted partial
    (bit [p] of byte 12 clear, [p] > 0, the byte read after lowering)
    is a copy of the partial before it. With {!Thirty} rhythm timbres, 222-251 repeat 192-221 and
    252-255 are zero. Padding is zero. *)

val rhythm_timbres : t -> rhythm_count
(** How many rhythm timbres the ROM holds. A rhythm key plays rhythm
    timbre 0-29 or 0-63 accordingly. *)

val rhythm_keys : int
(** 85 rhythm keys, MIDI keys 24-108. *)

val rhythm_setup : t -> string
(** [rhythm_keys] × 4 bytes as the ROM has them: timbre, level, pan,
    reverb. *)

val reserve : t -> string
val pan : t -> string
val programs : t -> string

val rhythm_max : t -> string
val patch_max : t -> string
val system_max : t -> string

val timbre_max : t -> string
(** {!padded_timbre} bytes: the common maxima, the partial maxima four
    times, then zeros for the padding. *)
