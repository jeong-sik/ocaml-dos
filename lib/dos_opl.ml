(* The OPL2's and the OPL3's voice registers. See dos_opl.mli. *)

let register_count = 0xF6

type chip = Opl2 | Opl3

let bank = 0x100

type t = { chip : chip; regs : Bytes.t (* bank 0, then bank 1 on an OPL3 *) }

let banks = function Opl2 -> 1 | Opl3 -> 2

let create ?(chip = Opl2) () = { chip; regs = Bytes.make (banks chip * bank) '\000' }

let chip t = t.chip

let new_register = 0x105
let new_bit = 0x01

(* 000h-0F5h, and 100h-1F5h on an OPL3: the byte at [reg] *)
let slot t reg =
  let b = reg / bank and r = reg mod bank in
  if reg >= 0 && b < banks t.chip && r < register_count then Some reg else None

let write t reg v = Option.iter (fun i -> Bytes.set_uint8 t.regs i (v land 0xFF)) (slot t reg)

let register t reg = match slot t reg with Some i -> Bytes.get_uint8 t.regs i | None -> 0

let opl3_mode t =
  match t.chip with Opl2 -> false | Opl3 -> register t new_register land new_bit <> 0

module C = Dos_snap_codec

(* The first bank as the OPL2 has always written it; an OPL3's second
   bank follows, a byte a register. *)
let write_state w t =
  for reg = 0 to register_count - 1 do
    C.put w ~what:"OPL2 register" C.byte (Bytes.get_uint8 t.regs reg)
  done;
  match t.chip with
  | Opl2 -> ()
  | Opl3 ->
    for reg = bank to bank + register_count - 1 do
      C.put_u8 w ~what:"OPL3 register" C.byte (Bytes.get_uint8 t.regs reg)
    done

let read_state r t =
  for reg = 0 to register_count - 1 do
    Bytes.set_uint8 t.regs reg (C.get r ~what:"OPL2 register" C.byte)
  done;
  match t.chip with
  | Opl2 -> ()
  | Opl3 ->
    for reg = bank to bank + register_count - 1 do
      Bytes.set_uint8 t.regs reg (C.get_u8 r ~what:"OPL3 register" C.byte)
    done
