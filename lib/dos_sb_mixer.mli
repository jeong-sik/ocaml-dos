(** The Sound Blaster mixers (RFC 0008): the SB Pro 2's CT1345 and the
    SB16's CT1745, as a program reads and writes them through the card's
    index port (224h) and value port (225h), and the gains they put on the
    DACs and the FM chip. A mixer is a chip of its own: a DSP reset leaves
    it alone. Neither chip filters the sound or mixes a CD, line or
    microphone input: this machine has none.

    {b CT1345 (SB Pro 2).} 00h resets it, 04h voice, 0Ah microphone, 0Ch
    input, 0Eh stereo switch and output filter, 22h master, 26h FM, 28h
    CD, 2Eh line. A register reads back what it keeps of a write, with
    bits 4 and 0 of the volumes and 0Eh reading 1; 00h reads 00h, as
    DOSBox reads them. An index with no CT1345 register reads 0Ah, as
    DOSBox answers such indices, and drops writes. That includes 02h, 06h
    and 08h, the SB 2.0 mixer's registers, which DOSBox does answer on an
    SB Pro. The filter bits (0Ch, 0Eh bit 5) are kept and read back.
    Reset and power-on put voice, master, FM and CD at full volume and
    the rest at 0.

    {b CT1745 (SB16).} The Guide's Figure 4-3:
    - 30h-3Ah hold 5-bit levels in bits 7-3, 2dB a step, 31 at 0dB: master,
      voice, MIDI (the FM chip), CD and line, left then right, and the
      microphone. Bits 2-0 read 0.
    - 3Bh-47h (PC speaker, output and input switches, gains, AGC, tone)
      read back as written, every bit, as the Guide gives them. They
      change no sound: on a card the output gains and the tone would, and
      DOSBox-staging leaves them out too. The PC speaker does not pass
      through this card.
    - 04h, 22h, 26h, 28h and 2Eh are the CT1345's voice, master, MIDI, CD
      and line volumes over the new registers: a write sets each side's
      level to its nibble times two plus one, so nibble n is -(60 - 4n) dB
      as the Guide gives it; a read gives each side's level over two in
      its nibble. 0Ah sets the microphone to its three bits times four
      plus one and reads that back over four, as DOSBox-staging maps it:
      n is -(60 - 8n) dB, where the Guide gives -(42 - 6n) dB. The
      microphone has no source, so only the reads of 3Ah show it.
    - 0Eh keeps the SB Pro's stereo switch (bit 1) for the DSP's old
      commands, as DOSBox-staging does, and reads 11h with it.
    - 00h resets it and reads 00h. Every other index reads 0Ah and drops
      writes. 80h-82h are the card's, not this chip's ({!Dos_sb}).
    Reset and power-on put master, voice, MIDI and CD at 31 (0dB), as
    DOSBox-staging's ctmixer_reset does, the stereo switch off, and the
    rest at the Guide's defaults: line and microphone 0, 3Ch 1Fh, 3Dh
    15h, 3Eh 0Bh, the tone registers 80h, the others 0. The Guide's 24 (-14dB) for master, voice
    and MIDI would play a game that never sets the mixer 28dB below the
    SB 2.0. *)

type chip = Ct1345 | Ct1745

type t

val create : chip -> t
(** The chip as after a reset, its index at 00h. *)

val index : t -> int
(** The register 224h selects. *)

val set_index : t -> int -> unit

val write : t -> before:(unit -> unit) -> int -> unit
(** A write of 225h to the selected register. [before] runs first when
    the write changes or resets a register, so a listener can turn the
    time before it into sound. *)

val read : t -> int
(** A read of 225h: the selected register as above. *)

val stereo : t -> bool
(** The stereo switch, 0Eh bit 1. *)

val gain_unity : int
(** The gain that leaves a level as it is: 2{^24}. *)

val dac_gains : t -> int * int
(** The left and right gain on the DACs, out of {!gain_unity}: the voice
    volume times the master volume.
    - CT1345: step n of 7 is [-(7 - n) x 11/3] dB, step 0 -46dB, after the
      Guide's 0 to 7 as -46dB to 0dB with step 4 at -11dB.
    - CT1745: level n of 31 is [-(31 - n) x 2] dB.
    Each step is [round(4096 x 10^(dB/20))]; the two are multiplied. Full
    volume, as after a reset, is {!gain_unity}, so a card whose mixer is
    never set sounds as loud as an SB 2.0. *)

val fm_gains : t -> int * int
(** The same for the FM chip: the FM (MIDI) volume times the master. *)

(** {1 Snapshot} *)

val write_state : Dos_snap_codec.writer -> t -> unit
(** The index and the registers, a byte each; the CT1745's stereo switch
    after them. A CT1345 writes the bytes the SB Pro 2's record had before
    this module. *)

val read_state : Dos_snap_codec.reader -> t -> unit
(** Overwrites [t], made by {!create} with the saved chip. Raises
    [Dos_snap_codec.Invalid] on a register holding bits it does not
    keep. *)
