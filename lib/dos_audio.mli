(** Sound as PCM samples (RFC 0006). A sample is the average of the
    machine's sound level over the CPU cycles it covers: sample [i] covers
    cycles [b i] to [b (i + 1)), where [b i = start + i * cpu_hz / rate]. A level
    that holds over part of a sample counts by the cycles it holds, so the
    same sequence of levels always gives the same samples, at any rate.

    The module only listens. A caller asks it to {!render} up to a cycle
    before anything that changes the level, and hands it the level as a
    function of the cycle. Nothing here reads a clock or changes the
    machine. *)

type t

val opl2_rate : int
(** 49716 Hz, the rate the machine's sound is taken at. The YM3812 at
    3.579545 MHz (14.31818 MHz / 4) makes one sample every 72 clocks,
    49715.92 a second (ModdingWiki, "OPL chip"), so its samples are a
    little longer than these: each of these blends two neighbouring chip
    samples by the cycles it shares with them, a weight that turns once
    every 12 s. *)

val opl2_pit_ticks : int
(** 24: the PIT counts at 14.31818 MHz / 12, a third of the OPL2's clock,
    so the chip's 72 clocks a sample are 24 PIT ticks: [24 * speed] CPU
    cycles at any CPU speed. *)

val create : cpu_hz:int -> rate:int -> start:int -> t
(** Samples from cycle [start] on: a machine whose sound is turned on, or
    restored from a snapshot, at that cycle. Raises [Invalid_argument]
    unless [0 < rate <= cpu_hz]: every sample is then at least one cycle
    long. *)

val render : t -> until:int -> (int -> int * int) -> unit
(** [render t ~until source] covers cycles {!position} to [until]. [source
    c] is the level at cycle [c] and the first cycle after [c] at which it
    may change: the level holds over every cycle in between. Each sample
    whose last cycle is now covered is finished. Nothing happens when
    [until] is not after {!position}. Raises [Invalid_argument] when the
    source gives a next cycle that is not after [c]. *)

val position : t -> int
(** The first cycle not yet covered. *)

val take : t -> Bytes.t
(** The samples finished since the last [take], signed 16-bit little
    endian, mono. A sample past the 16-bit range is clipped. *)

val clipped : t -> int
(** How many samples so far were clipped. *)

val wav_header : rate:int -> data_bytes:int -> Bytes.t
(** The 44 bytes in front of {!take}'s samples in a WAV file: RIFF WAVE,
    PCM, mono, 16 bits, [rate] samples a second, [data_bytes] of
    samples. *)

(** {1 Sources} *)

val speaker_high : int
(** The PC speaker's level when its cone is out. Out and in are the two
    levels; in is 0. A quarter of the 16-bit range leaves room for the
    other sources of RFC 0006. *)

val speaker : Dos_pit.t -> data:bool -> speed:int -> int -> int * int
(** The PC speaker as a source. Its cone follows the AND of port 61h bit 1
    ([data]) and the OUT of PIT channel 2 ([pit]) (DOSBox-staging
    intel8255.cpp). [speed] is the CPU cycles per PIT tick. Between two
    writes to ports 42h, 43h (channel 2) and 61h the level only changes
    where OUT does, so the source walks {!Dos_pit.peek_out} and
    {!Dos_pit.next_change}. Neither changes the counter, so sound leaves
    the machine's snapshot as it was. The PIT must not have been called
    past the cycles asked for. *)

val sb_step : int
(** The level of one step of the Sound Blaster's 8-bit DAC. A full swing
    (-128..127) takes half the 16-bit range, so the speaker and the FM
    chip still fit beside it. *)

val sb_level : int -> int
(** The level of a DAC output of -128..127 ({!Dos_sb.output_at}). The DSP
    says where its DAC next changes by itself (the codes of an ADPCM
    byte) and tells the caller before any other change
    ({!Dos_sb.on_output}). *)

val fm_shift : int
(** The OPL2's output ({!Dos_opl_synth.output}) is halved to become a
    level. The chip's 16-bit range then takes half of the mixer's, as the
    DAC's full swing does, and the speaker still fits beside them. A
    channel at full volume swings about +-4084 before the halving. *)

val fm_level : int -> int
(** The level of an OPL2 sample. Between two of its samples (72 of its
    clocks) the chip holds, so the source is constant over them. *)
