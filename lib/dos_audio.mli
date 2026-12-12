(** Sound as PCM samples (RFC 0006). A sample is the average of the
    machine's sound level over the CPU cycles it covers: sample [i] covers
    cycles [b i] to [b (i + 1)), where [b i = start + i * cpu_hz / rate].
    A level that holds over part of a sample counts by the cycles it
    holds, so the same sequence of levels always gives the same samples,
    at any rate. The left and right levels are averaged apart (RFC 0008);
    a mono sample is the average of both.

    The module only listens. A caller asks it to {!render} up to a cycle
    before anything that changes the level, and hands it the level as a
    function of the cycle. Nothing here reads a clock or changes the
    machine. *)

type t

type channels =
  | Mono    (** one sample a frame: the left and right sums over twice the frame's cycles *)
  | Stereo  (** two samples a frame, left then right *)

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

val create : channels:channels -> cpu_hz:int -> rate:int -> start:int -> t
(** Frames from cycle [start] on: a machine whose sound is turned on, or
    restored from a snapshot, at that cycle. Raises [Invalid_argument]
    unless [0 < rate <= cpu_hz]: every frame is then at least one cycle
    long. *)

val render : t -> until:int -> (int -> int * int * int) -> unit
(** [render t ~until source] covers cycles {!position} to [until]. [source
    c] is the left and right levels at cycle [c] and the first cycle after
    [c] at which either may change: both hold over every cycle in
    between. Each frame whose last cycle is now covered is finished.
    Nothing happens when [until] is not after {!position}. Raises
    [Invalid_argument] when the source gives a next cycle that is not
    after [c].

    For a source whose left and right are equal, [Mono] gives the samples
    a one-channel mixer gives. With [S] the level summed over a frame's
    [n] cycles, [round (2S / 2n) = round (S / n)], halves away from zero
    (RFC 0008 design note 1). A level on one side only is
    halved in [Mono]. *)

val position : t -> int
(** The first cycle not yet covered. *)

val take : t -> Bytes.t
(** The frames finished since the last [take], signed 16-bit little
    endian samples, left before right in [Stereo]. A sample past the
    16-bit range is clipped. *)

val clipped : t -> int
(** How many samples so far were clipped; a [Stereo] frame counts each
    side. *)

val frame_bytes : channels -> int
(** The bytes of one frame in {!take}: 2 for [Mono], 4 for [Stereo]. *)

val wav_header : channels:channels -> rate:int -> data_bytes:int -> Bytes.t
(** The 44 bytes in front of {!take}'s frames in a WAV file: RIFF WAVE,
    PCM, 1 or 2 channels, 16 bits, [rate] frames a second, [data_bytes]
    of frames. *)

(** {1 Sources} *)

val speaker_high : int
(** The PC speaker's level when its cone is out. Out and in are the two
    levels; in is 0. A quarter of the 16-bit range leaves room for the
    other sources of RFC 0006. *)

val speaker : Dos_pit.t -> data:bool -> speed:int -> int -> int * int
(** The PC speaker's level at a cycle and its next change. The caller
    puts the level on both sides of its {!render} source. Its cone follows the AND of port 61h bit 1
    ([data]) and the OUT of PIT channel 2 ([pit]) (DOSBox-staging
    intel8255.cpp). [speed] is the CPU cycles per PIT tick. Between two
    writes to ports 42h, 43h (channel 2) and 61h the level only changes
    where OUT does, so the source walks {!Dos_pit.peek_out} and
    {!Dos_pit.next_change}. Neither changes the counter, so sound leaves
    the machine's snapshot as it was. The PIT must not have been called
    past the cycles asked for. *)

val sb_shift : int
(** A Sound Blaster DAC output is halved, rounding down: a full swing
    takes half the 16-bit range, so the speaker and the FM chip still fit
    beside it. An 8-bit sample's step is 128. *)

val sb_level : int -> int
(** The level of a signed 16-bit DAC output ({!Dos_sb.output_at}). The DSP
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

val midi_shift : int
(** A MIDI module's left and right ({!Midi_synth.left}) are halved to
    become levels, as the DAC's and the FM chip's are: its 16-bit range
    takes half the mixer's. The module is a box on the MIDI out of the
    MPU-401 or the DSP, so no Sound Blaster mixer scales it. *)

val midi_level : int -> int
(** The level of one side of a MIDI module's sample. The module makes a
    sample at each of the FM chip's ticks and holds it until the next
    (RFC 0009 decision 1). *)
