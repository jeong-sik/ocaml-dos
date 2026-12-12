(** One of an AT's two 8237A DMA controllers. The first moves bytes:
    channels 0-3 on ports 00h-0Fh, with the page registers that hold bits
    16-23 of each channel's address (87h channel 0, 83h channel 1, 81h
    channel 2, 82h channel 3). The second moves 16-bit words: channels 4-7
    on the even ports C0h-DEh (register n at C0h + 2n), with the page
    registers 8Fh, 8Bh, 89h and 8Ah.

    A program sets a channel up through the ports: address and count, low
    byte then high byte through one shared flip-flop; the mode; the mask.
    A device then moves one unit at a time through it with {!pull}: a
    byte on the first controller, a word on the second. Each unit advances
    the address by one (down, if the mode says so) inside its page and
    takes one from the count. The unit that takes the count below zero is
    the terminal count (TC): the status register shows it until a read of
    the status clears it. At TC an auto-initialize channel reloads its
    address and count from the values last written; any other channel
    masks itself and its count reads FFFFh.

    On the second controller address and count count words. The word's
    byte address is the 16-bit address shifted left by one, above it the
    page register's bits 1-7 (bit 0 is not used), so a channel moves
    inside a 128KB page. A word is little-endian: the low byte is at the
    even address.

    The behaviour follows DOSBox-staging [src/hardware/dma.cpp] and 86Box
    [src/dma.c]. Outside the model: the command register (08h write), the
    software request register (09h), memory-to-memory transfers, the
    demand/single/block/cascade distinction (a device pulls one unit at a
    time), and channel 4's cascade of the first controller. A read of a
    write-only register (09h-0Ch, 0Eh, 0Fh; D2h-D8h, DCh, DEh on the second)
    returns FFh, as in DOSBox; 86Box returns the last value written there.
    The model answers only the even ports C0h-DEh, as DOSBox does. The AT
    does not decode A0 there, so on the AT the odd ports C1h-DFh likely
    answer as the even port below them (확인 필요). *)

(** The unit a controller moves: the first moves bytes, the second
    words. A device that takes one cannot be handed the other. *)
type byte
type word

type 'unit t

val create : unit -> byte t
(** The first controller at power-on: every channel masked, every
    register zero, flip-flop low. *)

val create_second : unit -> word t
(** The second controller at power-on, the same way. *)

(** A channel of this controller. On the second, [Channel0] is DMA 4,
    [Channel1] DMA 5, [Channel2] DMA 6 and [Channel3] DMA 7. *)
type channel = Channel0 | Channel1 | Channel2 | Channel3

val port_in : _ t -> int -> int option
(** A read of port [p]: [Some] for this controller's 16 ports and four
    page registers, [None] for a port it does not answer. *)

val port_out : _ t -> int -> int -> bool
(** A write of a byte to port [p]; [false] for a port this controller does
    not answer. *)

(** {1 Devices} *)

(** What one DMA cycle on a channel gave the device. *)
type pull =
  | Masked  (** The channel is masked: nothing moved. *)
  | Data of { value : int; terminal : bool }
      (** A memory-to-device ("read") transfer moved the unit at the
          channel's address: a byte (0-FFh) on the first controller, a
          word (0-FFFFh) on the second. [terminal] is true on the TC
          unit. *)
  | No_data of { terminal : bool }
      (** A verify, device-to-memory ("write") or illegal transfer type:
          the address and count moved but memory was not read. The model
          never writes memory for a device that has nothing to give. *)

val pull : _ t -> mem:Bytes.t -> channel -> pull
(** One cycle on the channel. The physical address, as above, is taken
    modulo the size of [mem]; so is the second byte of a word. *)

(** {1 Snapshot} *)

val write_state : Dos_snap_codec.writer -> _ t -> unit
(** The channels and the flip-flop. The controller's kind is not
    written: the reader creates the controller it expects. *)

val read_state : Dos_snap_codec.reader -> _ t -> unit
