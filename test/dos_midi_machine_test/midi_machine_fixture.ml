(* What the machine MIDI tests share: the checks, a GM bank and an MT-32
   ROM made here, and the writes that send MIDI bytes to the machine. *)

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

let checki name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %d want %d\n%!" name got want
  end

module S = Midi_synth
module B = Sf2_builder

let cpu_hz = Dos_ports.speed_hz Dos_ports.pc_speed
let rate = Dos_audio.opl2_rate
let fm_cycles = Dos_audio.opl2_pit_ticks * (cpu_hz / Dos_ports.pit_hz)
let mpu_data = 0x330
let mpu_command = 0x331
let mpu_reset = 0xFF
let uart_mode = 0x3F
let dsp_write = 0x22C
let dsp_uart = 0x34
let dsp_midi_byte = 0x38

(* ---------- MIDI ---------- *)

let note_on = [ 0x90; 60; 127 ]
let note_off = [ 0x80; 60; 0 ]
let hard_left = [ 0xB0; 10; 0 ]
let mt32_note_on = [ 0x91; 60; 127 ] (* part 1 listens on channel 2 *)
let mt32_note_off = [ 0x81; 60; 0 ]
let mt32_hard_left = [ 0xB1; 10; 0 ]

(* Roland DT1 to [base] + [n] on the MT-32, 7-bit address arithmetic *)
let dt1 base n data =
  let linear = ((base lsr 16) * 128 * 128) + (((base lsr 8) land 0x7F) * 128) + (base land 0x7F) + n in
  let a = [ linear / (128 * 128); (linear / 128) mod 128; linear mod 128 ] in
  let sum = List.fold_left ( + ) 0 (a @ data) in
  (0xF0 :: [ 0x41; 0x10; 0x16; 0x12 ]) @ a @ data @ [ (128 - (sum mod 128)) mod 128; 0xF7 ]

(* a bank of one looped constant: a held note is a constant level *)
let constant = 16000

let bank =
  let points = Array.make 2000 constant in
  match
    Midi_sf2.parse
      (B.build
         [ B.sample ~loop:(100, 1900) points ]
         [ { B.i_global = None; i_zones = [ B.zone ~gens:[ (Midi_sf2.gen_sample_modes, 1) ] 0 ] } ]
         [ { B.bank = 0; program = 0; p_global = None; p_zones = [ B.zone 0 ] } ])
  with
  | Ok b -> b
  | Error e -> failwith ("the test bank: " ^ e)

let gm = S.General_midi bank
(* the test ROM of 256 waves: its made-up timbres only name waves it has *)
let wide = Mt32_rom_builder.wide_rom ()
let mt32 = S.Mt32 wide

(* ---------- the machine ---------- *)

let ports m = m.Dos_state.ports

(* The machine at [cycle]: the CPU's count and the port side's time
   together, as a step leaves them. *)
let advance m cycle =
  let cpu = Dos_machine.cpu_of m in
  Cpu86.load_state cpu { (Cpu86.save_state cpu) with Cpu86.saved_cycles = cycle };
  Dos_ports.set_now (ports m) cycle

let run m writes =
  List.iter
    (fun (cycle, port, v) ->
      advance m cycle;
      Dos_ports.port_out (ports m) port v)
    writes

let samples b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))

let take m ~cycle =
  match Dos_ports.take_audio (ports m) ~cycle with
  | Some b -> samples b
  | None -> [||]

type path = Mpu | Uart | Byte_38

let path_name = function Mpu -> "330h" | Uart -> "22Ch in UART mode" | Byte_38 -> "38h"

(* a machine keeping the settings of [midi]'s device *)
let machine ?(midi = gm) path =
  let midi = S.kind midi in
  match path with
  | Mpu -> Dos_machine.create ~mpu401:true ?midi ()
  | Uart | Byte_38 -> Dos_machine.create ~sound_blaster:Dos_sb.Sb2 ?midi ()

(* the writes before any MIDI byte *)
let setup = function
  | Mpu -> [ (0, mpu_command, uart_mode) ]
  | Uart -> [ (0, dsp_write, dsp_uart) ]
  | Byte_38 -> []

(* The writes that send [bytes] from [cycle] on, a cycle apart: byte [i]
   reaches the module at [cycle + i] whatever the path. *)
let sends path ~cycle bytes =
  List.concat
    (List.mapi
       (fun i b ->
         let at = cycle + i in
         match path with
         | Mpu -> [ (at, mpu_data, b) ]
         | Uart -> [ (at, dsp_write, b) ]
         | Byte_38 -> [ (at, dsp_write, dsp_midi_byte); (at, dsp_write, b) ])
       bytes)

let rec gcd a b = if b = 0 then a else gcd b (a mod b)

(* sound turned on [late] cycles in starts its frames where a start at 0
   has frame [frames] *)
let frames = rate / gcd cpu_hz rate
let late = frames * cpu_hz / rate

let save_exn m =
  match Dos_snapshot.save m with
  | Ok s -> s
  | Error e -> failwith (Dos_snapshot.save_error_to_string e)

