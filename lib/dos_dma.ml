(* An AT's two 8237A controllers, as a DOS program and a device drive
   them. See dos_dma.mli. *)

type controller = First | Second

(* The unit a controller moves; only the interface tells them apart. *)
type byte
type word

type channel = Channel0 | Channel1 | Channel2 | Channel3

let numbered = [| Channel0; Channel1; Channel2; Channel3 |]
let index = function Channel0 -> 0 | Channel1 -> 1 | Channel2 -> 2 | Channel3 -> 3

(* Mode register bits 3-2, in the data sheet's order: 00 verify, 01 write
   (device to memory), 10 read (memory to device), 11 illegal. *)
type transfer = Verify | Device_to_memory | Memory_to_device | Illegal

let transfers = [| Verify; Device_to_memory; Memory_to_device; Illegal |]

let transfer_index = function
  | Verify -> 0 | Device_to_memory -> 1 | Memory_to_device -> 2 | Illegal -> 3

type state = {
  mutable base_address : int;  (* the value last written; auto-init reloads it *)
  mutable address : int;       (* the current address, 16 bits *)
  mutable base_count : int;
  mutable count : int;         (* the current count: units left, minus one *)
  mutable page : int;          (* address bits 16-23; on the second controller bits 1-7 are 17-23 *)
  mutable masked : bool;
  mutable terminal : bool;     (* TC reached since the last status read *)
  mutable auto_init : bool;
  mutable decrement : bool;
  mutable transfer : transfer;
}

type 'unit t = {
  controller : controller;
  channels : state array;
  mutable high_next : bool;  (* the byte pointer flip-flop: the next access is the high byte *)
}

let fresh () =
  { base_address = 0; address = 0; base_count = 0; count = 0; page = 0; masked = true;
    terminal = false; auto_init = false; decrement = false; transfer = Verify }

let make controller =
  { controller; channels = Array.init (Array.length numbered) (fun _ -> fresh ()); high_next = false }

let create () : byte t = make First
let create_second () : word t = make Second

let chan t ch = t.channels.(index ch)

(* The 16 registers by number: 0-7 are the channels' addresses (even) and
   counts (odd); 8-15 are the controller's own registers. The first
   controller has them at ports 00h-0Fh, the second at the even ports
   C0h-DEh: the AT wires its A1-A4 to the chip. The model answers the even
   ports only, as DOSBox-staging's dma.cpp does. *)
type register =
  | Address of channel
  | Count of channel
  | Status_command          (* 08h: read status, write command *)
  | Request                 (* 09h *)
  | Single_mask             (* 0Ah *)
  | Mode                    (* 0Bh *)
  | Clear_flip_flop         (* 0Ch *)
  | Temporary_master_clear  (* 0Dh: read temporary, write master clear *)
  | Clear_masks             (* 0Eh *)
  | All_masks               (* 0Fh *)

let controller_ports = 0x10
let channel_registers = 8
let second_base = 0xC0
let second_spacing = 2

let control_registers =
  [| Status_command; Request; Single_mask; Mode; Clear_flip_flop; Temporary_master_clear;
     Clear_masks; All_masks |]

let register_of_number n =
  if n < channel_registers then
    let ch = numbered.(n lsr 1) in
    if n land 1 = 0 then Address ch else Count ch
  else control_registers.(n - channel_registers)

(* The register a port names on this controller. *)
let register_number t p =
  match t.controller with
  | First -> if p < controller_ports then Some p else None
  | Second ->
    let offset = p - second_base in
    if offset >= 0 && offset < controller_ports * second_spacing && offset mod second_spacing = 0
    then Some (offset / second_spacing)
    else None

(* The page registers sit where the IBM AT put them: 87h, 83h, 81h, 82h
   for channels 0-3, 8Fh, 8Bh, 89h, 8Ah for channels 4-7. *)
let page_channel t p =
  match t.controller, p with
  | First, 0x87 | Second, 0x8F -> Some Channel0
  | First, 0x83 | Second, 0x8B -> Some Channel1
  | First, 0x81 | Second, 0x89 -> Some Channel2
  | First, 0x82 | Second, 0x8A -> Some Channel3
  | (First | Second), _ -> None

(* Bits of the bytes written to 0Ah, 0Bh and 0Fh. *)
let channel_bits = 0x03
let mask_set = 0x04
let transfer_shift = 2
let mode_auto_init = 0x10
let mode_decrement = 0x20

(* Reading a write-only register floats the bus. *)
let write_only_read = 0xFF

(* The temporary register holds a byte only during a memory-to-memory
   transfer, which the model does not run. *)
let temporary_register = 0x00

let byte_pointer t =
  let high = t.high_next in
  t.high_next <- not high;
  high

let half ~high v = if high then (v lsr 8) land 0xFF else v land 0xFF
let set_half ~high old v = if high then (old land 0x00FF) lor (v lsl 8) else (old land 0xFF00) lor v

(* The low nibble of the status is TC per channel, cleared by this read.
   The high nibble is the channels whose device asks (DREQ); no device of
   this machine asks yet. *)
let read_status t =
  let tc = ref 0 in
  Array.iteri
    (fun i c ->
      if c.terminal then tc := !tc lor (1 lsl i);
      c.terminal <- false)
    t.channels;
  !tc

(* Master clear resets the controller, not the channels' programming: the
   flip-flop, the status and the masks (all set). Mode, address and count
   survive, as on the discrete 8237 (86Box dma_xt8237_master_clear). *)
let master_clear t =
  t.high_next <- false;
  Array.iter (fun c -> c.terminal <- false; c.masked <- true) t.channels

let controller_in t n =
  match register_of_number n with
  | Address ch -> half ~high:(byte_pointer t) (chan t ch).address
  | Count ch -> half ~high:(byte_pointer t) (chan t ch).count
  | Status_command -> read_status t
  | Temporary_master_clear -> temporary_register
  | Request | Single_mask | Mode | Clear_flip_flop | Clear_masks | All_masks -> write_only_read

let controller_out t n v =
  let selected () = t.channels.(v land channel_bits) in
  match register_of_number n with
  | Address ch ->
    let c = chan t ch and high = byte_pointer t in
    c.base_address <- set_half ~high c.base_address v;
    c.address <- set_half ~high c.address v
  | Count ch ->
    let c = chan t ch and high = byte_pointer t in
    c.base_count <- set_half ~high c.base_count v;
    c.count <- set_half ~high c.count v
  | Status_command -> ()  (* the command register is outside the model *)
  | Request -> ()         (* so is the software request *)
  | Single_mask -> (selected ()).masked <- v land mask_set <> 0
  | Mode ->
    let c = selected () in
    c.transfer <- transfers.((v lsr transfer_shift) land channel_bits);
    c.auto_init <- v land mode_auto_init <> 0;
    c.decrement <- v land mode_decrement <> 0
  | Clear_flip_flop -> t.high_next <- false
  | Temporary_master_clear -> master_clear t
  | Clear_masks -> Array.iter (fun c -> c.masked <- false) t.channels
  | All_masks -> Array.iteri (fun i c -> c.masked <- v land (1 lsl i) <> 0) t.channels

let port_in t p =
  let p = p land 0xffff in
  match register_number t p with
  | Some n -> Some (controller_in t n)
  | None -> Option.map (fun ch -> (chan t ch).page) (page_channel t p)

let port_out t p v =
  let p = p land 0xffff and v = v land 0xff in
  match register_number t p with
  | Some n -> controller_out t n v; true
  | None ->
    match page_channel t p with
    | Some ch -> (chan t ch).page <- v; true
    | None -> false

type pull =
  | Masked
  | Data of { value : int; terminal : bool }
  | No_data of { terminal : bool }

(* Address and count are 16 bits. The address moves inside its page: the
   page register does not carry. *)
let address_mask = 0xFFFF
let page_shift = 16

(* The second controller moves words. Its address counts words: the
   address lines A1-A16 are the 16-bit address and A17-A23 the page
   register's bits 1-7, so bit 0 of the page is not used and the address
   moves inside a 128KB page (DOSBox-staging DmaChannel::SetPage). A word
   is little-endian, low byte at the even address. *)
let word_page_mask = 0xFE
let word_shift = 1
let byte_bits = 8

let read_unit t ~mem c =
  let size = Bytes.length mem in
  match t.controller with
  | First -> Bytes.get_uint8 mem (((c.page lsl page_shift) lor c.address) mod size)
  | Second ->
    let at = (((c.page land word_page_mask) lsl page_shift) lor (c.address lsl word_shift)) mod size in
    Bytes.get_uint8 mem at lor (Bytes.get_uint8 mem ((at + 1) mod size) lsl byte_bits)

let pull t ~mem ch =
  let c = chan t ch in
  if c.masked then Masked
  else begin
    let value =
      match c.transfer with
      | Memory_to_device -> Some (read_unit t ~mem c)
      | Verify | Device_to_memory | Illegal -> None
    in
    c.address <- (if c.decrement then c.address - 1 else c.address + 1) land address_mask;
    let terminal = c.count = 0 in
    c.count <- (c.count - 1) land address_mask;
    if terminal then begin
      c.terminal <- true;
      if c.auto_init then begin
        c.address <- c.base_address;
        c.count <- c.base_count
      end
      else c.masked <- true
    end;
    match value with
    | Some value -> Data { value; terminal }
    | None -> No_data { terminal }
  end

module C = Dos_snap_codec

let transfer_r = C.range 0 (Array.length transfers - 1)

(* The full pattern fails the build when a field is added, until the
   snapshot carries it. *)
let write_channel w
    { base_address; address; base_count; count; page; masked; terminal; auto_init; decrement;
      transfer } =
  let put what r v = C.put w ~what r v in
  put "DMA base address" C.word base_address;
  put "DMA address" C.word address;
  put "DMA base count" C.word base_count;
  put "DMA count" C.word count;
  put "DMA page" C.byte page;
  C.put_bool w masked;
  C.put_bool w terminal;
  C.put_bool w auto_init;
  C.put_bool w decrement;
  put "DMA transfer" transfer_r (transfer_index transfer)

let read_channel r c =
  let get what rng = C.get r ~what rng in
  c.base_address <- get "DMA base address" C.word;
  c.address <- get "DMA address" C.word;
  c.base_count <- get "DMA base count" C.word;
  c.count <- get "DMA count" C.word;
  c.page <- get "DMA page" C.byte;
  c.masked <- C.get_bool r;
  c.terminal <- C.get_bool r;
  c.auto_init <- C.get_bool r;
  c.decrement <- C.get_bool r;
  c.transfer <- transfers.(get "DMA transfer" transfer_r)

(* The controller's kind is the caller's: it creates the controller
   before reading. *)
let write_state w { controller = _; channels; high_next } =
  Array.iter (write_channel w) channels;
  C.put_bool w high_next

let read_state r t =
  Array.iter (read_channel r) t.channels;
  t.high_next <- C.get_bool r
