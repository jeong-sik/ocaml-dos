(** The YM3812 (OPL2) making sound from its voice registers (RFC 0006
    stage 5): 18 operators in 9 channels, FM and additive connection,
    feedback, the four waveforms, the envelope with its rate table, key
    scaling of rate and level, tremolo and vibrato, and the rhythm mode's
    five drums. CSM speech mode is not made.

    Given an OPL3's register file ({!Dos_opl.chip}), the YMF262 (RFC
    0008): 36 operators in 18 channels, the second nine from the second
    bank. Its waveform select is always on. In OPL3 mode (105h bit 0)
    E0h-F5h pick one of eight waveforms, and C0h bits 4 and 5 send a
    channel to output A (left) and B (right); outside it there are four
    waveforms and every channel goes to both outputs. 104h bits 0-5 join
    channels 0+3, 1+4, 2+5, 9+12, 10+13, 11+14 into 4-operator channels
    in either mode: the first channel's A0h and B0h play and key all four
    operators, and the second channel's C0h bits route them. Writing 104h
    or 105h starts and stops no note. Outputs C and D (C0h bits 6 and 7)
    are not wired on the cards this machine has. Everything else
    (envelope, LFOs, rhythm, noise) is the OPL2's.

    Everything is integers in the chip's own units (see {!Dos_opl_tables}):
    a phase of 2^19 a turn whose top 10 bits pick a point of the
    waveform, attenuations added as logarithms and turned into a level
    once, through the exponent table.

    This state is the sound's observer, not the machine's: a synthesizer
    starts when sound is turned on, and a snapshot does not carry it
    (RFC 0006 decision 4). Its sample counter is machine time, so what is
    written after it starts sounds the same whenever it started; what was
    sounding before is not known ({!create}).

    Sources: the YM3812 Application Manual's tables (Table 3-1 multiples,
    3-2 rate key scaling, 3-4/3-5 level key scaling, 3-6 envelope times,
    3-8 feedback, 3-9 rhythm slots, 3-10 waveforms); Jeffrey S. Lee,
    "Programming the AdLib/Sound Blaster FM Music Chips" (register
    layout); the log-sin and exponent tables and the rhythm phase bits as
    the die analyses (Gambrell and Niemitalo, "OPLx decapsulated"; the
    YM2413 rhythm study at github.com/andete/ym2413) describe them. *)

type t

val create : Dos_opl.t -> tick:int -> t
(** A synthesizer playing the register file from the chip's sample [tick]
    on: that sample's index from cycle 0 (the cycle over 24 PIT ticks).
    The envelope's step pattern, both LFOs and the noise run on the index,
    so a note written from then on makes the same samples as in a
    synthesizer started earlier.

    What came before [tick] is not known. Every envelope is at its
    quietest and in release. A channel whose key-on bit is already set
    counts as held, so it sounds only after a key-off and a new key-on. An
    operator counts its phase from [tick] until its next key-on; rhythm
    mode's hi-hat, snare and cymbal read the phases of the hi-hat's and
    the cymbal's operators, so those three match an earlier start only
    once both operators have been keyed. *)

val written : t -> int -> unit
(** [written t reg]: register [reg] of the file changed. Call it after
    {!Dos_opl.write}, at the sample the write belongs to. A key-on bit
    that rises starts the attack and puts the operator's phase at 0; one
    that falls starts the release. *)

val sample : t -> unit
(** Makes the next sample (one every 72 clocks of the chip, 49715.92 a
    second) and moves every phase, envelope and LFO on by one sample. *)

val output : t -> int * int
(** The last sample, left and right: the sum of the channels as the chip
    sends it to its DAC. One channel at full volume swings about +-4084,
    on the OPL3 as on the OPL2; ymfm's YMF262 counts twice that, so its
    outputs reach the 16-bit edge with half as many channels.
    (0, 0) before the first {!sample}.

    An OPL2 has one output: both values are the same 16-bit sum in the
    DAC's floating-point steps (a 10-bit mantissa with its sign and a
    3-bit exponent, manual 3-4). An OPL3's outputs A and B are each held
    in the 16-bit range, without those steps: its YAC512 DAC takes 16
    bits. *)

val clipped : t -> int
(** How many samples went past the 16-bit range and were held at its
    edge; an OPL3 counts each output. *)

type operator = Modulator | Carrier
(** The two operators of a channel: the first, at the channel's register
    offset (00h-02h, 08h-0Ah, 10h-12h), and the second, three further. *)

val envelope : t -> channel:int -> operator -> int option
(** The envelope of the operator, in steps of 0.1875 dB: 0 is full volume,
    511 silent. Without total level, key scaling or tremolo. [None] when
    [channel] is not 0-8 (0-17 on an OPL3). *)
