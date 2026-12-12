(** A Sound Blaster 2.0 DSP (version 2.01), Pro 2 DSP (3.02) or 16 DSP
    (4.05) at port 220h: its ports, its timing, and what its DACs put out
    ({!output_at}). The card plays through DMA channel 1 (the SB16's
    16-bit transfers through channel 5) and asks on IRQ 7. The module
    stands alone: a caller hands it the first DMA controller and memory,
    and turns a [true] from {!advance} into an IRQ. The SB16 carries the
    second DMA controller ({!dma16}).

    {b Ports.} 226h resets: write 1, then 0, and 20µs later the read data
    holds AAh. 22Ch takes commands and their parameter bytes; reading it
    tells whether the DSP takes a byte now (bit 7 clear). 22Ah gives the
    DSP's answers in order, and repeats the last one when none is left.
    22Eh bit 7 says an answer is waiting, and reading 22Eh acknowledges
    the IRQ.

    {b Digitized sound.} 40h sets the time constant TC: one byte every
    256 - TC µs. 14h plays one block of length + 1 bytes. 48h sets the
    auto-init block length and 1Ch plays such blocks until DAh or a reset.
    91h and 90h are the same with the 48h length. ADPCM blocks take the
    same paths with fewer bytes a second: 74h/75h (4-bit, a byte every 2
    sample times), 76h/77h (2.6-bit, 3), 16h/17h (2-bit, 4) play once,
    7Dh, 7Fh and 1Fh are their auto-init forms. The odd codes and the
    auto-init forms send a reference byte first; this model times it like
    the block's other bytes. 15h plays as 14h, as in DOSBox. A block queued
    behind another takes its own format's byte time from its first byte.
    The DSP takes each byte
    from the DMA channel when its time comes and hands it to the DAC. On a
    masked channel it waits. At the end of each block it raises the IRQ.
    D0h pauses and D4h continues. A 14h during an auto-init block plays
    after that block, which ends the auto-init run.

    {b MIDI.} 34h and 35h enter UART mode: every later byte written to
    22Ch is MIDI out, which goes nowhere, until a reset (86Box). 38h
    sends one byte. 36h and 37h do nothing, as in 86Box.

    {b IRQ.} Block ends, F2h (10µs later) and 80h (silence of length + 1
    bytes) raise it. A raise while the last one is not yet acknowledged
    through 22Eh is lost, as on the card's line into an edge-triggered PIC.

    {b SB Pro 2.} The same DSP commands, E1h answering 3.02, and a CT1345
    mixer at 224h (index) and 225h (value): 00h resets it, 04h voice, 0Ah
    microphone, 0Ch input, 0Eh stereo switch and output filter, 22h
    master, 26h FM, 28h CD, 2Eh line. A register reads back what it
    keeps of a write, with bits 4 and 0 of the volumes and 0Eh reading 1;
    00h reads 00h, as DOSBox reads them. An index with no CT1345 register
    reads 0Ah, as DOSBox answers such indices. That includes 02h, 06h and
    08h, the SB 2.0 mixer's registers, which DOSBox does answer on an SB
    Pro.
    The filter bits (0Ch, 0Eh bit 5) are kept and read back but do not
    filter the sound.
    Reset and power-on put voice, master, FM and CD at full volume and
    the rest at 0. A DSP reset leaves the mixer alone. With 0Eh bit 1 set,
    the 8-bit DMA bytes alternate between the DACs, the first after a
    reset going right ({!output_at}). The SB 2.0 has no mixer: 224h and
    225h are not its ports.

    {b SB16.} Everything above but the CT1345 mixer, E1h answering 4.05,
    and DSP 4.xx's own commands (Creative's Guide, chapter 6):
    - 41h and 42h set the rate in samples a second, high byte first; 42h
      sets the same rate, as in DOSBox-staging. 40h goes back to the time
      constant. Whichever set it, the old commands take one unit a sample
      time, stereo or not (a program doubles the rate for SB Pro stereo),
      and Bxh and Cxh take one frame: each unit of a stereo frame takes
      half a sample time, as DOSBox-staging counts them.
    - Bxh (16-bit) and Cxh (8-bit) take a mode byte and a length: bit 2
      of the command asks for auto-init, whose length becomes the 48h
      length; bit 4 of the mode is signed data, bit 5 stereo. The input
      bit and the FIFO bit change nothing, as in DOSBox-staging.
    - D0h, D4h and DAh pause, continue and end the auto-init run of an
      8-bit transfer, D5h, D6h and D9h of a 16-bit one; each leaves the
      other kind alone.
    - E3h answers Creative's copyright line with its NUL.
    - F3h raises the 16-bit IRQ, at once, as in DOSBox-staging.
    The DSP plays one transfer at a time, as DOSBox-staging does. A 16-bit
    block ends with the 16-bit IRQ, which a read of 22Fh acknowledges (it
    reads FFh); an 8-bit block ends with the 8-bit IRQ, acknowledged
    through 22Eh. Both share the card's line. D1h and D3h only set the
    flag D8h answers: the SB16's DACs always sound. The mixer at 224h and
    225h answers, at this stage, 00h (reset), 0Eh (the SB Pro's stereo
    switch, which DOSBox-staging keeps on the SB16 for the old commands),
    80h (IRQ 7: 04h), 81h (DMA 1 and 5: 22h) and 82h (the pending IRQs:
    bit 0 8-bit, bit 1 16-bit, and bit 5 set as DOSBox-staging reads it).
    Writes to 80h and 81h are dropped: the machine's wiring is fixed.
    Every other index reads 0Ah and drops writes.

    {b Sources.} DOSBox-staging [src/hardware/audio/soundblaster.cpp]
    (command lengths, reset delay, 0E0h/0E1h/0D8h/0F8h answers, the
    auto-init to single-cycle handoff, the lost IRQ) and 86Box
    [src/sound/snd_sb_dsp.c] (the 2Ah/AAh status bytes of a DSP 2.01-3.xx,
    the 8000h-byte auto-init length after reset). Where they differ: 86Box
    puts AAh in the read data at once, DOSBox 20µs later (this model);
    DOSBox resets the auto-init length to 0, 86Box to 8000h bytes (this
    model).

    {b Outside the model.} DMA input (24h), MIDI input, 0E2h, the DREQ
    bits of the DMA status, and a busy bit that toggles while DMA runs. Those commands still swallow
    their parameter bytes so the next command parses. *)

type t

type model = Sb2 | Sb_pro2 | Sb16
(** The card (RFC 0008): the Sound Blaster 2.0, Pro 2 or 16 described
    above. *)

val model_names : (string * model) list
(** The names command lines give the models: [2], [pro2], [16]. *)

val create : model -> t
(** Power-on: as after a reset whose AAh was already read (DOSBox's init
    leaves the DSP running with AAh as the last answer). *)

val model : t -> model
(** The card {!create} made. *)

val dma16 : t -> Dos_dma.word Dos_dma.t option
(** The second DMA controller (channels 4-7), on an SB16: this machine
    has it only with that card. The caller routes its ports to it: the
    even ports C0h-DEh and the page registers 89h, 8Ah, 8Bh and 8Fh. *)

val blaster : model -> string
(** The card's resources as the [BLASTER] variable writes them, without
    the MPU-401 field: [A220 I7 D1 T3] for the SB 2.0, [A220 I7 D1 T4]
    for the SB Pro 2, [A220 I7 D1 H5 T6] for the SB16 (port, IRQ, DMA
    channel, 16-bit DMA channel, type; Creative's install program writes
    the same fields). *)

val port_in : t -> int -> int option
(** A read of 226h, 22Ah, 22Ch or 22Eh, on an SB Pro 2 or 16 224h or
    225h, on an SB16 22Fh; [None] for any other port. *)

val port_out : t -> hz:int -> now:int -> int -> int -> bool
(** A write to 226h or 22Ch, or on an SB Pro 2 or 16 224h or 225h, at CPU cycle
    [now]; [false] for any other port. [hz] is the CPU's cycles per
    second: the DSP's delays and byte rate are in microseconds. *)

val due_at : t -> int
(** The CPU cycle of the DSP's next event, [max_int] when none is
    scheduled. *)

val irq_line : t -> bool
(** The DSP holds its IRQ line high: an IRQ raised and not yet
    acknowledged through 22Eh (8-bit) or 22Fh (16-bit), a reset or a new
    transfer. A caller whose PIC request
    has not been taken yet drops it when the line falls (DOSBox
    [PIC_DeActivateIRQ]). *)

val advance : t -> hz:int -> now:int -> dma:Dos_dma.byte Dos_dma.t -> mem:Bytes.t -> bool
(** Runs every event due by [now]: the end of a reset, timer IRQs, and the
    units of the playing block, taken from DMA channel 1 or, for a 16-bit
    block, from channel 5 of the card's own controller. [true] when the
    DSP raises an IRQ that was not pending: the machine asks the PIC. *)

(** {1 Sound (RFC 0006)} *)

val output_at : t -> int -> int * int * int
(** [output_at t c]: what the left and the right DAC put out at CPU cycle
    [c], as signed 16-bit levels, and the first cycle after [c] at which
    either may change by itself ([max_int] when both hold). An 8-bit
    sample v puts out (v - 80h) x 256, a signed one v x 256, a 16-bit
    sample itself (less 8000h when unsigned). On the SB Pro and before
    the speaker off puts out 0 (D3h, a reset, power-on; DOSBox
    [init_speaker_state]). The last sample holds after a block ends. Both
    DACs play the same, except for the PCM units of a stereo transfer:
    an old command's with the mixer's stereo switch on (SB Pro 2, SB16),
    or a Bxh or Cxh with the stereo mode bit.

    Stereo (RFC 0008): each such unit goes to one DAC at its own cycle,
    right, left, right, ... on an SB Pro 2, left, right, left, ... on an
    SB16. The side moves on with every unit, across blocks; only a DSP
    reset sends it back to the first side, so an odd block leaves the
    next one starting on the other. When the first DMA unit after a reset
    belongs to a one-unit block, it does not play and moves no side: a
    program that sends one byte before its stereo stream, as Creative
    advises, gets the stream's first unit on the first side
    (DOSBox-staging [first_transfer], issue 2942). The Guide's page 4-7
    says an SB Pro's first byte goes left; DOSBox-staging plays it right,
    and this model follows it. 10h bytes, ADPCM and mono transfers play
    on both DACs and move no side.

    ADPCM (RFC 0008): a reference byte (the first byte of 75h, 77h, 17h,
    7Dh, 7Fh, 1Fh) is a sample: it plays as one, sets the decoder's
    sample and puts its step row at 0. Every other ADPCM byte holds 2
    (4-bit), 3 (2.6-bit) or 4 (2-bit) codes, which play one after
    another over the byte's time: code [k] of [n] starts [k * d / n]
    cycles after the byte's own cycle, where [d] is the byte time in
    cycles. A code moves the decoder's sample
    by [((2m + 1) << row) >> 1] for its magnitude [m] (down when its sign
    bit is set), kept in 0..255; magnitude 0 moves the row down, the top
    magnitudes (5-7, 3, 1) move it up, within 4, 5 or 6 rows. A reset
    puts the decoder back at 80h in row 0 and holds the DAC at its value:
    codes still to come in that byte do not play. Valid for [c] from the
    last change told through {!on_output}. *)

val on_output : t -> (int -> unit) -> unit
(** [on_output t f]: [f at] runs just before {!output_at} or the gains
    change in a way they did not foretell, at CPU cycle [at] — a DMA byte
    at its own time, a 10h byte, D1h, D3h, a reset, a mixer write. [at]
    never goes back. The DACs are sound, not machine state: a snapshot
    does not carry them, and a restored DSP's DACs start at rest.

    The ADPCM decoder of an SB 2.0 is not carried either (RFC 0008: its
    record keeps today's bytes). A restored SB 2.0 starts it at 80h in
    row 0 and takes the next byte of a restored ADPCM block as codes, so
    its ADPCM values are off until the next reference byte, which only a
    new 75h, 77h, 17h, 7Dh, 7Fh or 1Fh sends. The SB Pro 2's and the
    SB16's records carry the decoder, the stereo side and the first-unit
    mark, so a restored card plays on as the saved one would. *)

val gain_unity : int
(** The gain that leaves a level as it is: 2{^24}. *)

val dac_gains : t -> int * int
(** The left and right gain on the DACs, out of {!gain_unity}: the voice
    volume (04h) times the master volume (22h). Step n of 7 is
    [-(7 - n) x 11/3] dB, step 0 -46dB, after the Guide's 0 to 7 as -46dB
    to 0dB with step 4 at -11dB. Full volume, as after a reset, is
    {!gain_unity}, so an SB Pro 2 whose mixer is never set sounds as loud
    as an SB 2.0. The SB 2.0 is always at {!gain_unity}; so is the SB16
    until its volumes come with their own stage (RFC 0008, 3b2). *)

val fm_gains : t -> int * int
(** The same for the FM chip: the FM volume (26h) times the master. *)

(** {1 Snapshot} *)

val write_state : Dos_snap_codec.writer -> t -> unit
(** The DSP. The SB 2.0's record keeps the bytes it had before the models
    (RFC 0008); the Pro 2's adds the mixer, the stereo turn and the ADPCM
    decoder after it. The SB16's is its own: three parameters, seven
    formats, each block's channels, the 16-bit IRQ and its timers, the
    rate in Hz, then its mixer, turn and decoder, and last the second DMA
    controller. *)

val read_state : Dos_snap_codec.reader -> t -> unit
(** Overwrites [t], made by {!create} with the saved model, with what
    {!write_state} wrote. Raises [Dos_snap_codec.Invalid] on a bad
    value. *)
