(** A Sound Blaster 2.0 DSP (version 2.01) at port 220h: its ports, its
    timing, and what its DAC puts out ({!output_at}). The card plays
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

type model = Sb2
(** The card (RFC 0008). [Sb2] is the Sound Blaster 2.0 described above;
    the SB Pro 2 and SB16 come with their own stages. *)

val create : model -> t
(** Power-on: as after a reset whose AAh was already read (DOSBox's init
    leaves the DSP running with AAh as the last answer). *)

val model : t -> model
(** The card {!create} made. *)

val blaster : model -> string
(** The card's resources as the [BLASTER] variable writes them, without
    the MPU-401 field: [A220 I7 D1 T3] for the SB 2.0 (port, IRQ, DMA
    channel, type; Creative's install program writes the same). *)

val port_in : t -> int -> int option
(** A read of 226h, 22Ah, 22Ch or 22Eh; [None] for any other port. *)

val port_out : t -> hz:int -> now:int -> int -> int -> bool
(** A write to 226h or 22Ch at CPU cycle [now]; [false] for any other
    port. [hz] is the CPU's cycles per second: the DSP's delays and byte
    rate are in microseconds. *)

val due_at : t -> int
(** The CPU cycle of the DSP's next event, [max_int] when none is
    scheduled. *)

val irq_line : t -> bool
(** The DSP holds its IRQ line high: raised and not yet acknowledged
    through 22Eh, a reset or a new transfer. A caller whose PIC request
    has not been taken yet drops it when the line falls (DOSBox
    [PIC_DeActivateIRQ]). *)

val advance : t -> hz:int -> now:int -> dma:Dos_dma.t -> mem:Bytes.t -> bool
(** Runs every event due by [now]: the end of a reset, timer IRQs, and the
    bytes of the playing block, taken from DMA channel 1. [true] when the
    DSP raises its IRQ: the machine asks the PIC. *)

(** {1 Sound (RFC 0006)} *)

val output_at : t -> int -> int * int
(** [output_at t c]: what the DSP's DAC puts out at CPU cycle [c],
    -128..127, and the first cycle after [c] at which that may change by
    itself ([max_int] when it holds). The value is an 8-bit sample less
    80h, or 0 while the speaker is off (D3h, a reset, power-on; DOSBox
    [init_speaker_state] for an SB Pro and before). The last sample holds
    after a block ends.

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
(** [on_output t f]: [f at] runs just before {!output_at} changes in a
    way it did not foretell, at CPU cycle [at] — a DMA byte at its own
    time, a 10h byte, D1h, D3h, a reset. [at] never goes back. The DAC
    and the ADPCM decoder are sound, not machine state: a snapshot does
    not carry them. A restored DSP starts at 80h in row 0 and takes the
    next byte of a restored ADPCM block as codes, so its ADPCM values are
    off until the next reference byte, which only a new 75h, 77h, 17h,
    7Dh, 7Fh or 1Fh sends (RFC 0008: the SB 2.0 record keeps today's
    bytes). *)

(** {1 Snapshot} *)

val write_state : Dos_snap_codec.writer -> t -> unit
val read_state : Dos_snap_codec.reader -> t -> unit
