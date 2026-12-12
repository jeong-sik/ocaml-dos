(** The YM3812 (OPL2) FM chip's voice registers (RFC 0006 stage 4): 01h
    (waveform select enable), 08h (CSM, note select), 20h-35h, 40h-55h,
    60h-75h, 80h-95h (operators), A0h-A8h, B0h-B8h, C0h-C8h (channels),
    BDh (depth, rhythm) and E0h-F5h (waveforms), as Jeffrey S. Lee's
    "Programming the AdLib/Sound Blaster FM Music Chips" lays them out.

    The YMF262 (OPL3, RFC 0008) has a second bank of the same layout at
    100h-1F5h for channels 9-17, and 104h (4-operator pairs) and 105h
    (NEW, OPL3 mode) in it. Which bank a port writes is the port side's
    business: here a register number is 9 bits.

    The timer registers 02h-04h are {!Dos_ports}'s: they never reach this
    module. Numbers from F6h up in a bank name no register and are
    dropped. The gaps inside the range (36h-3Fh, A9h-AFh, ...) hold what
    was written and play no part.

    The registers are machine state: a game sets a voice up once and
    plays notes on it later, so a snapshot carries them whether or not
    sound is on. *)

type t

type chip = Opl2 | Opl3

val register_count : int
(** F6h: registers 00h-F5h of a bank. *)

val bank : int
(** 100h: the second bank's registers are the first's plus this. *)

val create : ?chip:chip -> unit -> t
(** Power-on: every register 0, an [Opl2] unless [chip] says otherwise.
    The chip has no software reset of these registers; programs write
    them all at start. *)

val chip : t -> chip

val write : t -> int -> int -> unit
(** [write t reg v]: the low 8 bits of [v] into register [reg], 000h-0F5h,
    or 100h-1F5h on an OPL3. Any other [reg] is dropped. *)

val register : t -> int -> int
(** The value last written; 0 for a [reg] {!write} drops. *)

val new_register : int
(** 105h: bit 0 (NEW) turns OPL3 mode on. *)

val opl3_mode : t -> bool
(** An OPL3 with 105h bit 0 set. Always [false] on an OPL2. *)

val write_state : Dos_snap_codec.writer -> t -> unit
(** The first bank, as an OPL2's snapshot has always carried it, then on
    an OPL3 the second bank (RFC 0008). The chip is not written: the
    reader makes it from what came before ({!Dos_ports} from the Sound
    Blaster model). *)

val read_state : Dos_snap_codec.reader -> t -> unit
