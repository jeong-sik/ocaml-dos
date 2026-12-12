(** A Sound Blaster 2.0 DSP (version 2.01) or Pro 2 DSP (3.02) at port
    220h: its ports, its timing, and what its DACs put out ({!output_at}).
    The card plays
    through DMA channel 1 and asks on IRQ 7. The module stands alone: a caller hands it the DMA controller
    and memory, and turns a [true] from {!advance} into an IRQ.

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

type model = Sb2 | Sb_pro2
(** The card (RFC 0008): the Sound Blaster 2.0 or the Sound Blaster Pro 2
    described above. The SB16 comes with its own stage. *)

val model_names : (string * model) list
(** The names command lines give the models: [2], [pro2]. *)

val create : model -> t
(** Power-on: as after a reset whose AAh was already read (DOSBox's init
    leaves the DSP running with AAh as the last answer). *)

val model : t -> model
(** The card {!create} made. *)

val blaster : model -> string
(** The card's resources as the [BLASTER] variable writes them, without
    the MPU-401 field: [A220 I7 D1 T3] for the SB 2.0, [A220 I7 D1 T4]
    for the SB Pro 2 (port, IRQ, DMA channel, type; Creative's install
    program writes the same). *)

val port_in : t -> int -> int option
(** A read of 226h, 22Ah, 22Ch or 22Eh, or on an SB Pro 2 224h or 225h;
    [None] for any other port. *)

val port_out : t -> hz:int -> now:int -> int -> int -> bool
(** A write to 226h or 22Ch, or on an SB Pro 2 224h or 225h, at CPU cycle
    [now]; [false] for any other port. [hz] is the CPU's cycles per
    second: the DSP's delays and byte rate are in microseconds. *)

val due_at : t -> int
(** The CPU cycle of the DSP's next event, [max_int] when none is
    scheduled. *)

val irq_line : t -> bool
(** The DSP holds its IRQ line high: raised and not yet acknowledged
    through 22Eh, a reset or a new transfer. A caller whose PIC request
    has not been taken yet drops it when the line falls (DOSBox
    [PIC_DeActivateIRQ]). *)

val advance : t -> hz:int -> now:int -> dma:Dos_dma.byte Dos_dma.t -> mem:Bytes.t -> bool
(** Runs every event due by [now]: the end of a reset, timer IRQs, and the
    bytes of the playing block, taken from DMA channel 1. [true] when the
    DSP raises its IRQ: the machine asks the PIC. *)

(** {1 Sound (RFC 0006)} *)

val output_at : t -> int -> int * int * int
(** [output_at t c]: what the left and the right DAC put out at CPU cycle
    [c], as signed 16-bit levels, and the first cycle after [c] at which
    either may change by itself ([max_int] when both hold). An 8-bit
    sample v puts out (v - 80h) x 256; the speaker off puts out 0 (D3h,
    a reset, power-on; DOSBox [init_speaker_state] for an SB Pro and
    before). The
    last sample holds after a block ends. Both DACs play the same, except
    for the 8-bit DMA bytes of an SB Pro 2 with its stereo switch on.

    Stereo (RFC 0008): each such byte goes to one DAC at its own cycle,
    right, left, right, ... The side moves on with every byte, across
    blocks; only a DSP reset sends it back to the right, so an odd block
    leaves the next one starting on the left. When the first DMA byte
    after a reset belongs to a one-byte block, it does not play and moves
    no side: a program that sends one byte before its stereo stream, as
    Creative advises, gets the stream's first byte on the right
    (DOSBox-staging [first_transfer], issue 2942). The Guide's page 4-7
    says the first byte goes left; DOSBox-staging plays a frame's first
    byte right, and this model follows it. 10h bytes, ADPCM and mono
    transfers play on both DACs and move no side.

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
    new 75h, 77h, 17h, 7Dh, 7Fh or 1Fh sends. An SB Pro 2's record carries
    the decoder, the stereo side and the first-byte mark, so a restored
    Pro 2 plays on as the saved one would. *)

val gain_unity : int
(** The gain that leaves a level as it is: 2{^24}. *)

val dac_gains : t -> int * int
(** The left and right gain on the DACs, out of {!gain_unity}: the voice
    volume (04h) times the master volume (22h). Step n of 7 is
    [-(7 - n) x 11/3] dB, step 0 -46dB, after the Guide's 0 to 7 as -46dB
    to 0dB with step 4 at -11dB. Full volume, as after a reset, is
    {!gain_unity}, so an SB Pro 2 whose mixer is never set sounds as loud
    as an SB 2.0. The SB 2.0 is always at {!gain_unity}. *)

val fm_gains : t -> int * int
(** The same for the FM chip: the FM volume (26h) times the master. *)

(** {1 Snapshot} *)

val write_state : Dos_snap_codec.writer -> t -> unit
val read_state : Dos_snap_codec.reader -> t -> unit
