(** A DAC on the first parallel port (RFC 0008): a Covox Speech Thing or a
    Disney Sound Source. Both take an unsigned 8-bit sample at the data
    port (378h); 80h is silence.

    {b Covox.} The byte written is the DAC's value at once.

    {b Disney Sound Source.} The data port only latches the byte. Bit 3
    of the control port (37Ah) drives pin 17, SELECT IN, inverted. When
    the bit goes from 1 to 0 the pin rises, and the latched byte goes into
    a FIFO of 16 places, or is dropped when the FIFO is full (the Guide
    strobes with 0Ch, then 04h). The FIFO's front is the DAC's value, and
    is one of the 16. On a 7 kHz grid from cycle 0 the front leaves,
    unless it is the last: the DAC keeps the last sample. Bit 6 of the
    status port (379h), pin 10, is 1 while the FIFO is full. The FIFO
    starts with one silent sample.

    {b Ports.} The data and control ports read back what was written last.
    Every status bit other than the Disney's bit 6 reads 0, as in
    DOSBox-staging.

    {b Time.} The Disney's FIFO is machine state: it drains whether sound
    is on or not. It moves only when asked ({!pull}), by arithmetic. A
    listener walks a copy drain by drain ({!step}); both give the same
    FIFO at the same drain. Sources: the {i DSS Programmer's Guide}
    (archive.org [dss-programmers-guide]) for the 16-level FIFO, its
    7 kHz clock, the pin 17 edge, pin 10 and the power-on state;
    DOSBox-staging [covox.cpp], [disney.cpp], [lpt_dac.cpp] (GPL,
    behaviour only) for the silent first sample, the front counted among
    the 16 and the other status bits. DOSBox-staging clocks on bit 3 going
    from 0 to 1; this module follows the Guide. *)

type kind = Covox | Disney

val kind_names : (string * kind) list
(** The names a command line gives: [covox], [disney]. *)

type t

val create : kind -> t
(** At power-on: data 80h, control 0Ch (pin 17 low, as the BIOS leaves
    it), a Disney's FIFO holding one 80h, at drain 0. *)

val kind : t -> kind
val copy : t -> t

val data_port : int
(** 378h. The status port is [data_port + 1], the control port
    [data_port + 2]. *)

val status_port : int
val control_port : int

(** {1 Time} *)

val drain_hz : int
(** 7000: the Disney's FIFO drains at 7 kHz (the Guide gives 7 kHz +-5%). *)

val drains_by : cpu_hz:int -> int -> int
(** The drains counted by a CPU cycle: drain [k] is at second
    [k / drain_hz], on a grid from cycle 0. *)

val drain_cycle : cpu_hz:int -> int -> int
(** The first cycle by which drain [k] is counted:
    [drains_by ~cpu_hz (drain_cycle ~cpu_hz k) = k]. *)

val drained : t -> int
(** The drains counted since power-on. A Covox counts none. *)

val pull : t -> drain:int -> unit
(** Counts the drains up to [drain]. Raises [Invalid_argument] for a
    drain before {!drained}. A Covox ignores it. *)

val step : t -> unit
(** Counts one drain, as {!pull} to [drained t + 1] does. A Covox counts
    none: walk a copy only while it is {!waiting}. *)

val waiting : t -> bool
(** A Disney's FIFO holds more than its front, so the next drain moves
    it. Never for a Covox. *)

(** {1 Ports} *)

val write_data : t -> int -> unit

val read_data : t -> int

val write_control : t -> drain:int -> int -> unit
(** Counts the drains up to [drain], then takes the byte. *)

val read_control : t -> int

val status : t -> drain:int -> int
(** Counts the drains up to [drain], then reads the status port. *)

val output : t -> int
(** The DAC as a signed 16-bit value: [(v - 80h) lsl 8] for the 8-bit
    value [v], as an 8-bit Sound Blaster sample. *)

(** {1 Snapshot} *)

val write_state : Dos_snap_codec.writer -> t -> unit
(** The kind, the data and control latches; for a Disney the FIFO and the
    drain count. *)

val read_state : Dos_snap_codec.reader -> t
(** Raises [Dos_snap_codec.Invalid] on a value outside its field's
    range. *)
