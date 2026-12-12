(** The Texas Instruments SN76496, the three-voice sound chip of the PCjr
    and the first Tandy 1000 (RFC 0008, 「Tandy·PCjr 3음」).

    {b Registers.} Eight: the 10-bit periods of tones 0-2, the 4-bit
    attenuations of tones 0-2 and the noise, and the noise control. A
    byte with bit 7 set selects register [(v lsr 4) land 7] and writes its
    low four bits; a byte with bit 7 clear writes the selected register
    again: bits 5-0 become a tone period's high six bits, or bits 3-0 an
    attenuation or the noise control. Nothing can be read back.

    {b Ticks.} The chip runs at 3.579545 MHz (14.31818 MHz / 4) and its
    counters at a sixteenth of that, so three of its ticks take sixteen
    PIT ticks ({!ticks_by}). At each tick every counter counts down; a
    tone whose counter reaches 0 flips its output and starts again from
    its period, so a tone of period [p] is 3579545 / (32 [p]) Hz. A period
    of 0 counts as 400h, as on every TI-made chip. Changing a period does
    not restart its counter.

    {b Noise.} The noise counter starts again from 32, 64 or 128 ticks
    (noise control 0-2: the clock over 512, 1024, 2048), or from twice
    tone 2's period (3). Each time it does, a 17-bit shift register moves
    one place towards bit 0, which is the noise output; the new bit 16 is
    bit 2 XOR bit 3 for white noise (control bit 2 set) and bit 2 alone
    for periodic noise. From its reset value 10000h the white sequence
    repeats every 32767 shifts and the periodic one every 15, a pulse one
    shift long. A write to the noise control resets it.

    {b Output.} Each voice adds its level while its output is 1: an
    attenuation of [n] is [-2n] dB of {!channel_full} and 15 is off. The
    output never goes below 0, as the chip's does.

    {b Power-on.} Attenuations at 15 (silent), periods and noise control
    0, counters 0, outputs 0, the shift register at its reset value, tone
    0's period selected. MAME's chip resets with no attenuation, and with
    a noise period of 0 (a shift every tick) until the noise control is
    first written; here the noise control 0 gives 32 ticks from the
    start. A Tandy's or PCjr's BIOS is taken to silence the chip before a
    game runs (RFC 0008: to be checked), and this machine has no such
    BIOS.

    {b Time.} The chip is machine state: its counters run whether sound is
    on or not. They move only when asked ({!pull}), by arithmetic, so a
    machine that never writes the chip pays nothing for it. A listener
    walks a copy tick by tick ({!step}); both give the same chip at the
    same tick. Sources: MAME [src/devices/sound/sn76496.cpp] (BSD-3), the
    SN76496 variant; DOSBox-staging [tandy_sound.cpp] (GPL, behaviour
    only) for the ports. *)

type t

val create : unit -> t
(** The chip at power-on, at tick 0. *)

val copy : t -> t

val tick : t -> int
(** The ticks the chip has counted since power-on. *)

val ticks_by : speed:int -> int -> int
(** The ticks counted by a CPU cycle, at [speed] cycles a PIT tick: tick
    [k] is at PIT tick [16k / 3], on a grid from cycle 0. *)

val tick_cycle : speed:int -> int -> int
(** The first cycle by which tick [k] is counted:
    [ticks_by ~speed (tick_cycle ~speed k) = k]. *)

val pull : t -> tick:int -> unit
(** Counts the ticks up to [tick]. Raises [Invalid_argument] for a tick
    before {!tick}. *)

val step : t -> unit
(** Counts one tick, as {!pull} to [tick t + 1] does. *)

val write : t -> tick:int -> int -> unit
(** Counts the ticks up to [tick], then takes a byte. *)

val channel_full : int
(** A voice's level with no attenuation: 7FFFh / 4, so the four voices
    together fill the positive half of the 16-bit range. *)

val level : t -> int
(** The sum of the levels of the voices whose output is 1. *)

val silent : t -> bool
(** Every attenuation at 15: {!level} is 0 whatever the counters do,
    until a write. *)

(** {1 Snapshot} *)

val write_state : Dos_snap_codec.writer -> t -> unit
(** The registers, the selected register, the four counters, the three
    tone outputs, the shift register and the tick. *)

val read_state : Dos_snap_codec.reader -> t -> unit
(** Overwrites [t]. Raises [Dos_snap_codec.Invalid] on a value outside
    its field's range. A value in range that no chip reaches (a shift
    register of 0, say) still counts as {!pull} and {!step} agree. *)
