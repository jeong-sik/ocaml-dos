(* RFC 0009 stage 6: the MIDI module in the machine (the module on its
   own: the midi_ tests). The bytes of the MPU-401, of the DSP's UART mode
   and of its 38h reach the module start_audio was given: a held note
   sounds at the module's level, halved, on the side it is panned to,
   from the FM chip's first tick at or after the byte. Sound turned on late
   gives the samples a start at 0 gives from there, the MT-32's too. A
   COM program that plays a note through 330h sounds; the samples are
   the same however often the host takes them, and with sound on or off
   the machine takes the same path and saves the same snapshot. *)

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
let mt32 = S.Mt32 (Mt32_rom_builder.wide_rom ())

(* The module's left and right once a note held on [bytes] has settled. *)
let settled bytes =
  let s = S.create ~rate ~tick:0 gm in
  List.iter (S.byte s) bytes;
  for _ = 1 to rate / 10 do
    S.sample s
  done;
  (S.left s, S.right s)

(* How many samples the module makes after [bytes] before its left is
   heard: the envelope's delay and the first steps of its attack. *)
let heard_after bytes =
  let s = S.create ~rate ~tick:0 gm in
  List.iter (S.byte s) bytes;
  let k = ref 0 in
  S.sample s;
  while Dos_audio.midi_level (S.left s) = 0 do
    S.sample s;
    incr k
  done;
  !k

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

let machine = function
  | Mpu -> Dos_machine.create ~mpu401:true ()
  | Uart | Byte_38 -> Dos_machine.create ~sound_blaster:Dos_sb.Sb2 ()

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

let left_of s = Array.init (Array.length s / 2) (fun i -> s.(2 * i))
let right_of s = Array.init (Array.length s / 2) (fun i -> s.((2 * i) + 1))

(* the value most frames hold, and how many hold it *)
let plateau s =
  let counts = Hashtbl.create 16 in
  Array.iter (fun v -> if v <> 0 then Hashtbl.replace counts v (1 + Option.value ~default:0 (Hashtbl.find_opt counts v))) s;
  Hashtbl.fold (fun v n (bv, bn) -> if n > bn then (v, n) else (bv, bn)) counts (0, 0)

(* ---------- the three paths ---------- *)

(* The note-on's last byte reaches the module at [last], the first cycle
   of the FM chip's tick [note_tick] unless given. Up to frame 6213 a
   frame from cycle 0 is the 96 cycles from one before a tick's start
   (4772728 / 49716 = 96 - 8 / 49716), so a level a tick later is a
   frame later. *)
let note_tick = 1042
let tick_cycle = note_tick * fm_cycles
let off_at = 400_001
let until = 600_000

let play_note ?(channels = Dos_audio.Stereo) ?(midi = gm) ?(last = tick_cycle) path =
  let m = machine path in
  Dos_ports.start_audio ~channels ~midi (ports m) ~rate ~cycle:0;
  run m (setup path);
  let bytes = hard_left @ note_on in
  run m (sends path ~cycle:(last - List.length bytes + 1) bytes);
  run m (sends path ~cycle:off_at note_off);
  take m ~cycle:until

let test_paths () =
  let l, r = settled (hard_left @ note_on) in
  check "the module pans the note hard left" (l > 0 && r = 0);
  let want = l asr 1 in
  let mpu = play_note Mpu in
  List.iter
    (fun path ->
      let name = path_name path in
      let s = play_note path in
      let left = left_of s and right = right_of s in
      check (name ^ ": the same samples as 330h") (s = mpu);
      check (name ^ ": nothing on the right") (Array.for_all (( = ) 0) right);
      let v, n = plateau left in
      checki (name ^ ": the held note at the module's level, halved") v want;
      check (Printf.sprintf "%s: held over the note (%d frames)" name n) (n > (off_at - tick_cycle) / fm_cycles / 2);
      checki (name ^ ": silent after the note-off") left.(Array.length left - 1) 0)
    [ Mpu; Uart; Byte_38 ];
  (* the module hears a byte from the first tick that starts at or after
     it, as it hears bytes given before its first sample *)
  let left = left_of mpu and audible = note_tick + heard_after (hard_left @ note_on) in
  check "silent until the module would sound"
    (left.(audible) <> 0 && Array.for_all (( = ) 0) (Array.sub left 0 (audible - 1)));
  check "a byte a cycle before the tick: heard from that tick"
    (left_of (play_note ~last:(tick_cycle - 1) Mpu) = left);
  let later = left_of (play_note ~last:(tick_cycle + 1) Mpu) and span = (off_at / fm_cycles) - 2 in
  check "a byte a cycle after the tick: heard a tick later"
    (later <> left && Array.sub later 2 span = Array.sub left 1 span);
  let mono = play_note ~channels:Dos_audio.Mono Mpu in
  let v, _ = plateau mono in
  checki "mono: the average of the two sides" v (Float.to_int (Float.round (Float.of_int want /. 2.)));
  check "no module given: silent" (Array.for_all (( = ) 0) (play_note ~midi:S.Silent Mpu));
  (* 64 notes past 16 bits on each side: the module clips them, the
     mixer, at half the range, does not *)
  let chord =
    List.concat
      (List.init 4 (fun ch -> [ 0xB0 + ch; 7; 127 ] @ List.concat (List.init 16 (fun k -> [ 0x90 + ch; 40 + k; 127 ]))))
  in
  let m = machine Mpu in
  Dos_ports.start_audio ~midi:gm (ports m) ~rate ~cycle:0;
  run m (sends Mpu ~cycle:tick_cycle chord);
  let loud = take m ~cycle:until in
  check "a loud chord: the module's clips are counted"
    (Dos_ports.audio_clipped (ports m) > Some 0 && Array.for_all (fun v -> abs v <= 16384) loud);
  let m = machine Mpu in
  run m (setup Mpu @ sends Mpu ~cycle:tick_cycle note_on);
  check "sound off: no samples" (Dos_ports.take_audio (ports m) ~cycle:until = None)

(* ---------- a late start ---------- *)

let rec gcd a b = if b = 0 then a else gcd b (a mod b)

(* sound turned on [late] cycles in starts its frames where a start at 0
   has frame [frames] *)
let frames = rate / gcd cpu_hz rate
let late = frames * cpu_hz / rate

let test_late_start ~midi ~on ~off name =
  let writes =
    setup Mpu @ sends Mpu ~cycle:(late + 50_001) on @ sends Mpu ~cycle:(late + 250_003) off
  in
  let stop = late + 400_000 in
  let early = machine Mpu in
  Dos_ports.start_audio ~midi (ports early) ~rate ~cycle:0;
  run early writes;
  let from_start = take early ~cycle:stop in
  let later = machine Mpu in
  advance later late;
  Dos_ports.start_audio ~midi (ports later) ~rate ~cycle:late;
  run later writes;
  let from_late = take later ~cycle:stop in
  check (name ^ ": the note sounds") (Array.exists (( <> ) 0) from_late);
  checki (name ^ ": frames from the late start") (Array.length from_late) (Array.length from_start - frames);
  check (name ^ ": turned on late, the samples a start at 0 gives from there")
    (from_late = Array.sub from_start frames (Array.length from_start - frames))

(* ---------- a COM program ---------- *)

let w16 n = Printf.sprintf "%c%c" (Char.chr (n land 0xff)) (Char.chr ((n lsr 8) land 0xff))
let mov_dx p = "\xba" ^ w16 p
let out_al b = "\xb0" ^ String.make 1 (Char.chr b) ^ "\xee" (* mov al,b; out dx,al *)
let in_al = "\xec" (* in al,dx *)
let wait n = "\xb9" ^ w16 n ^ "\xe2\xfe" (* mov cx,n; loop $ *)
let outs bytes = String.concat "" (List.map out_al bytes)

(* A driver's start: a reset and its FEh, UART mode; then a note held
   for 65535 loops, its note-off, a wait, exit. *)
let program =
  mov_dx mpu_command ^ out_al mpu_reset ^ mov_dx mpu_data ^ in_al
  ^ mov_dx mpu_command ^ out_al uart_mode
  ^ mov_dx mpu_data ^ outs note_on ^ wait 0xFFFF
  ^ outs note_off ^ wait 0x2000
  ^ "\xcd\x20"

let budget = 2_000_000

let save_exn m =
  match Dos_snapshot.save m with
  | Ok s -> s
  | Error e -> failwith (Dos_snapshot.save_error_to_string e)

let play ?(every = 0) ?(audio = true) () =
  let m = Dos_machine.create ~mpu401:true () in
  Dos_machine.load_com m program;
  if audio then Dos_machine.start_audio ~midi:gm m ~rate;
  let buf = Buffer.create 65536 in
  let take () = Option.iter (Buffer.add_bytes buf) (Dos_machine.take_audio m) in
  let n = ref 0 in
  while (not (Dos_machine.exited m)) && !n < budget do
    ignore (Dos_machine.step m);
    incr n;
    if every > 0 && !n mod every = 0 then take ()
  done;
  take ();
  (m, !n, samples (Buffer.to_bytes buf))

let test_program () =
  let m, steps, s = play () in
  check "the program ends" (Dos_machine.exited m);
  let l, r = settled note_on in
  let want = Float.to_int (Float.round (Float.of_int ((l asr 1) + (r asr 1)) /. 2.)) in
  let v, n = plateau s in
  checki "the held note at the module's level" v want;
  (* 65535 loops of 5 cycles: 0.069 s *)
  check (Printf.sprintf "held for the wait (%d frames)" n) (n > rate / 20);
  checki "the end is silent" s.(Array.length s - 1) 0;
  checki "nothing clipped" (Option.value ~default:(-1) (Dos_machine.audio_clipped m)) 0;
  let _, _, eager = play ~every:1 () and _, _, some = play ~every:777 () in
  check "taking every step = taking once" (eager = s);
  check "taking every 777 steps = taking once" (some = s);
  let off, off_steps, none = play ~audio:false () in
  checki "sound off: the same steps" off_steps steps;
  checki "sound off: the same cycles" (Cpu86.cycles (Dos_machine.cpu_of off)) (Cpu86.cycles (Dos_machine.cpu_of m));
  check "sound off: no samples" (Array.length none = 0);
  check "sound on or off: the same snapshot" (save_exn off = save_exn m)

let () =
  test_paths ();
  test_late_start ~midi:gm ~on:note_on ~off:note_off "GM";
  test_late_start ~midi:mt32 ~on:mt32_note_on ~off:mt32_note_off "MT-32";
  test_program ();
  if !failed > 0 then begin
    Printf.eprintf "%d failed\n" !failed;
    exit 1
  end;
  print_endline "dos MIDI in the machine: all passed"
