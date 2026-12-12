(** The Gravis UltraSound's GF1 at base port 240h (RFC 0008, stages 6a to
    6c): its ports, the global registers, 1MB of sample DRAM, the DRAM DMA
    upload, the two timers, the 32 voices ({!Dos_gus_voice}) on their
    frame grid, the IRQ status, and the listener's copy.

    The registers follow the Gravis UltraSound SDK 2.10 (1993), chapter 2.
    Where the SDK says nothing the model takes DOSBox-staging's
    [src/hardware/gus.cpp] behaviour (GPL, read only for behaviour) or
    MAME's [src/devices/bus/isa/gus.cpp] (BSD-3), and the RFC names which.

    Ports, at base 240h:
    - 240h (2X0) mix control, write-only. Bit 3 enables the IRQ and DMA
      latches; the model gates only the IRQ line with it (DOSBox-staging),
      the DMA runs without. The board comes up with 0Bh, the latches on as
      ULTRINIT leaves them (DOSBox-staging's power-on value).
    - 246h (2X6) IRQ status, read-only: bit 2 timer 1, bit 3 timer 2, bit
      5 a wave flag of any active voice, bit 6 a volume flag of any, bit 7
      DMA terminal count.
    - 248h (2X8) timer status on reads (bit 6 timer 1 expired, bit 5
      timer 2, bit 7 either), an AdLib-style command latch on writes.
    - 249h (2X9) timer data, write-only, taken only while the latch holds
      04h ("Writing a 4 here selects the timer stuff"): bit 0 and 1 start
      timer 1 and 2, bit 6 and 5 mask their expired flags (the IRQ still
      comes, DOSBox-staging), bit 7 ("Clear Timer IRQ") clears both flags
      and the timers' IRQ status bits (MAME) and ignores the rest.
    - 342h (3X2) voice select, 343h (3X3) register select, 344h (3X4) data
      low byte, 345h (3X5) data high byte, 347h (3X7) the DRAM byte at the
      address 43h and 44h hold.

    A register is written with its high byte: a byte to 3X4 is latched, and
    the write to 3X5 writes the latched low byte with it (DOSBox-staging).
    A word OUT to 3X4 is that pair. 3X4 reads the low byte of a register
    and 3X5 the high byte; an 8-bit register is the high byte. Reading
    41h through 3X5 clears its terminal count flag and IRQ status bit 7,
    and writing 41h clears the flag (MAME). The registers the SDK does
    not mark readable read FFh (MAME).

    The voice registers 00h-0Dh (read at 80h-8Dh) are the voice 3X2
    selects, active or not. 8Fh names the first active voice with a flag
    up, looking round the active voices: bits 4-0 the voice, bit 5 set,
    bit 6 clear for its volume flag, bit 7 clear for its wave flag. Its
    3X5 read takes that voice's flags down and looks next from the
    flagged voice after it, so flagged voices take turns
    (DOSBox-staging; the SDK: "behave like a fifo"). With no flag up it
    reads E0h and the voice it named last.

    The IRQ line is high while the IRQ status is not zero, the mix control
    has enabled the latches and 4Ch bit 2 enables the GF1's IRQs (the SDK:
    "This bit MUST be set to get ANY of the GF1-generated IRQs";
    DOSBox-staging gates only the voice IRQs with it). The line does not
    pulse: a source that comes while it is high makes no new edge.

    Ports 2XA, 2XB (the IRQ and DMA latches), 2XF, 3X0, 3X1 (MIDI) and 3X6
    are not answered. The model's card is wired to IRQ 5 and DMA 3
    whatever the latches say. *)

type t

val create : unit -> t
(** Power-on: DRAM zero, the mix control 0Bh, every other register zero,
    14 voices active, each as {!Dos_gus_voice.create}, the GF1 held in
    reset (4Ch reads 0), nothing running. *)

(** {1 Ports} *)

val base_port : int
(** 240h. *)

val mix_port : int
val irq_status_port : int
val timer_control_port : int
val timer_data_port : int
val voice_port : int
val select_port : int
val data_low_port : int
val data_high_port : int
val dram_port : int

val dram_bytes : int
(** 1MB. *)

val port_in : t -> int -> int option
(** A read of one of the ports above that reads; [None] for any other. *)

val port_out : t -> now:int -> int -> int -> bool
(** A write at CPU cycle [now]; [false] for a port the card does not
    take. *)

val irq_line : t -> bool

val dram_byte : t -> int -> int
(** The DRAM byte at an address, taken modulo 1MB. *)

(** {1 Time}

    The timers and the DMA upload run by themselves. Their events happen
    at CPU cycles reckoned from the cycle each started, without rounding
    drift. Timer 1 ticks every 80 microseconds and timer 2 every 320: a
    timer counts up from its count register (46h, 47h) and expires on the
    tick past FFh, then starts over from the count it holds then. A new
    count takes effect from the next expiry (DOSBox-staging). The DMA
    takes one unit from channel 3 every [d] / 650 kHz, [d] being 41h bits
    3-4 plus one (the SDK: "The Maximum rate is approx 650 khz"). A masked
    channel moves nothing in that slot.

    The voices run while 4Ch bit 0 holds the GF1 out of reset: every
    active voice moves once a frame, 617400 / n frames a second for n
    active voices (the SDK's 1,000,000 / (1.619695497 n): 44.1kHz with
    14). The frames fall on a grid from the cycle the GF1 left reset or
    0Eh last changed the count. *)

val due_at : t -> hz:int -> int
(** The CPU cycle of the next event, [max_int] when nothing runs. [hz] is
    the CPU's cycles per second. *)

val advance : t -> hz:int -> now:int -> dma:Dos_dma.byte Dos_dma.t -> mem:Bytes.t -> unit
(** Runs every event due by [now]: timer expiries, DMA slots and the
    frames, the voices moved by {!Dos_gus_voice.run}. A port
    access at [now] sees the card after this. A DMA unit goes to DRAM at
    the DMA address, its top bit inverted when 41h bit 7 says so (every
    byte of 8-bit data, the odd bytes of 16-bit data). The upload ends at
    the terminal count, which sets 41h's flag and, with 41h bit 5, IRQ
    status bit 7. A transfer from the card (41h bit 1) moves the address
    but no byte reaches memory: {!Dos_dma} has no device-to-memory
    write. *)

val in_time : t -> hz:int -> cycle:int -> bool
(** No timer, DMA or frame grid started after [cycle] or has run an event
    past it.
    {!Dos_snapshot} refuses a card that has. It compares counts, so a
    crafted count does not wrap into the past. *)

(** {1 Sound}

    The card's sound is a level that holds from one change to the next:
    the sum the active voices give in their state of the moment, from the
    DRAM's bytes of the moment. It changes at each frame, after the
    voices move, and at each write that touches a voice or a DRAM byte. A
    listener walks a copy of the card ({!listen}) frame by frame. *)

val listen : t -> hz:int -> cycle:int -> t
(** A copy for the listener: the registers, the voices and the frame grid
    its own, its voices moved to the frames due by [cycle], the DRAM the
    card's own bytes, shared. Its DMA and timers are stopped, so nothing
    the copy runs writes DRAM. The card stays as it was. *)

val on_dram_write : t -> (int -> unit) -> unit
(** [on_dram_write t f]: [f at] runs just before a DRAM byte changes, with
    the CPU cycle it changes at: a DMA unit at its slot, a 3X7 write at
    its own cycle. Not machine state: a restored card has none. *)

val next_frame : t -> hz:int -> int
(** The CPU cycle of the next frame; [max_int] while the GF1 is in
    reset. *)

val frame : t -> unit
(** The frame: each active voice moves one step. Invalid_argument while
    the GF1 is in reset. *)

val sounding : t -> bool
(** 4Ch holds the GF1 out of reset (bit 0) and the DACs on (bit 1). *)

val sound_register : t -> bool
(** Whether a 3X5 write now, to the register 3X3 selects, can change what
    the card plays: a voice register, 0Eh or 4Ch. The DMA, DRAM address,
    timer and sampling registers cannot; their DRAM bytes reach the
    listener through {!on_dram_write}. *)

val level : t -> int * int
(** The left and right levels the active voices sum to now
    ({!Dos_gus_voice.output}), zero unless {!sounding}. A stopped voice
    still sounds the sample at its position (the SDK: "all voices are
    being summed in to the final output, even if they are not
    running"). *)

(** {1 Snapshot} *)

val write_state : Dos_snap_codec.writer -> t -> unit
(** The registers, the timers and the DMA with the cycles they started,
    the frame grid's start and frames, the voices, and the DRAM. *)

val read_state : Dos_snap_codec.reader -> t
(** A new card from what {!write_state} wrote; a value outside its field's
    range, or an IRQ status bit no source sets, is
    {!Dos_snap_codec.Invalid}. *)
