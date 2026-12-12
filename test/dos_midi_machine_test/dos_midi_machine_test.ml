(* RFC 0009 stage 6: the MIDI module in the machine (the module on its
   own: the midi_ tests). The bytes of the MPU-401, of the DSP's UART mode
   and of its 38h reach the module start_audio was given: a held note
   sounds at the module's level, halved, on the side it is panned to,
   from the FM chip's first tick at or after the byte. Sound turned on late
   gives the samples a start at 0 gives from there, the MT-32's too. A
   COM program that plays a note through 330h sounds; the samples are
   the same however often the host takes them, and with sound on or off
   the machine takes the same path and saves the same snapshot. *)

open Midi_machine_fixture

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

let play_note ?(channels = Dos_audio.Stereo) ?(midi = gm) ?(last = tick_cycle) ?(bytes = hard_left @ note_on)
    ?(off = note_off) path =
  let m = machine ~midi path in
  Dos_ports.start_audio ~channels ~midi (ports m) ~rate ~cycle:0;
  run m (setup path);
  run m (sends path ~cycle:(last - List.length bytes + 1) bytes);
  run m (sends path ~cycle:off_at off);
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
    (left.(audible) <> 0 && Array.for_all (( = ) 0) (Array.sub left 0 audible));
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

(* ---------- the MT-32's level and sides ---------- *)

(* The module alone, given [bytes] after the samples before [note_tick],
   at the machine's MIDI level *)
let module_alone device bytes n =
  let s = S.create ~rate ~tick:0 device in
  for _ = 1 to note_tick do
    S.sample s
  done;
  List.iter (S.byte s) bytes;
  Array.init n (fun _ ->
      S.sample s;
      (Dos_audio.midi_level (S.left s), Dos_audio.midi_level (S.right s)))

let side_frames = 3000

let test_mt32_sides () =
  let bytes = [ 0xB1; 10; 0 ] @ mt32_note_on in
  let s = play_note ~midi:mt32 ~bytes ~off:mt32_note_off Mpu in
  let got = Array.init side_frames (fun i -> (s.(2 * (note_tick + i)), s.((2 * (note_tick + i)) + 1))) in
  let want = module_alone mt32 bytes side_frames in
  check "MT-32: its left and right on the two sides at the MIDI level" (got = want);
  check "MT-32 panned left: the sides differ" (Array.exists (fun (l, r) -> l <> r) want)

(* ---------- what the module drops ---------- *)

(* A system exclusive message cut off by a note-on, and three bytes for
   the MT-32's display, which keeps none *)
let cut_off = [ 0xF0; 0x41; 0x91; 60; 1 ]
let display = [ 0xF0; 0x41; 0x10; 0x16; 0x12; 0x20; 0x00; 0x00; 65; 66; 67; (128 - ((0x20 + 65 + 66 + 67) mod 128)) mod 128; 0xF7 ]

let test_dropped () =
  let m = machine ~midi:mt32 Mpu in
  check "sound off: no MIDI counts" (Dos_machine.midi_dropped m = None);
  Dos_ports.start_audio ~midi:mt32 (ports m) ~rate ~cycle:0;
  run m (setup Mpu @ sends Mpu ~cycle:tick_cycle (cut_off @ display));
  ignore (take m ~cycle:until);
  check "the module's drops reach the machine"
    (Dos_machine.midi_dropped m = Some { S.sysex = 1; data_bytes = 3; queue_full = 0 })

(* ---------- a late start ---------- *)

let test_late_start ~midi ~on ~off name =
  let writes =
    setup Mpu @ sends Mpu ~cycle:(late + 50_001) on @ sends Mpu ~cycle:(late + 250_003) off
  in
  let stop = late + 400_000 in
  let early = machine ~midi Mpu in
  Dos_ports.start_audio ~midi (ports early) ~rate ~cycle:0;
  run early writes;
  let from_start = take early ~cycle:stop in
  let later = machine ~midi Mpu in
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

(* The same through an SB Pro 2's DSP: the note-on in UART mode, a reset
   that ends it (1 then 0 at 226h, wait for 22Eh's bit 7, read 22Ah's
   AAh), the note-off a byte at a time after 38h *)
let dsp_reset = 0x226
let dsp_read = 0x22A
let dsp_status = 0x22E
let data_ready = 0x80
let poll = in_al ^ "\xa8" ^ String.make 1 (Char.chr data_ready) ^ "\x74\xfb" (* in al,dx; test al,80h; jz poll *)

let dsp_program =
  mov_dx dsp_write ^ out_al dsp_uart ^ outs note_on ^ wait 0xFFFF
  ^ mov_dx dsp_reset ^ out_al 1 ^ out_al 0 ^ mov_dx dsp_status ^ poll ^ mov_dx dsp_read ^ in_al
  ^ mov_dx dsp_write ^ outs (List.concat_map (fun b -> [ dsp_midi_byte; b ]) note_off) ^ wait 0x2000
  ^ "\xcd\x20"

let budget = 2_000_000
let mpu_machine () = Dos_machine.create ~mpu401:true ~midi:Midi_settings.General_midi ()
let dsp_machine () = Dos_machine.create ~sound_blaster:Dos_sb.Sb_pro2 ~midi:Midi_settings.General_midi ()

let play ?(every = 0) ?(audio = true) ?(make = mpu_machine) ?(program = program) () =
  let m = make () in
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

let test_program name ~make ~program =
  let play = play ~make ~program in
  let m, steps, s = play () in
  check (name ^ ": the program ends") (Dos_machine.exited m);
  let l, r = settled note_on in
  let want = Float.to_int (Float.round (Float.of_int ((l asr 1) + (r asr 1)) /. 2.)) in
  let v, n = plateau s in
  checki (name ^ ": the held note at the module's level") v want;
  (* 65535 loops of 5 cycles: 0.069 s *)
  check (Printf.sprintf "%s: held for the wait (%d frames)" name n) (n > rate / 20);
  checki (name ^ ": the end is silent") s.(Array.length s - 1) 0;
  checki (name ^ ": nothing clipped") (Option.value ~default:(-1) (Dos_machine.audio_clipped m)) 0;
  let _, _, eager = play ~every:1 () and _, _, some = play ~every:777 () in
  check (name ^ ": taking every step = taking once") (eager = s);
  check (name ^ ": taking every 777 steps = taking once") (some = s);
  let off, off_steps, none = play ~audio:false () in
  checki (name ^ ": sound off, the same steps") off_steps steps;
  checki (name ^ ": sound off, the same cycles") (Cpu86.cycles (Dos_machine.cpu_of off))
    (Cpu86.cycles (Dos_machine.cpu_of m));
  check (name ^ ": sound off, no samples") (Array.length none = 0);
  check (name ^ ": sound on or off, the same snapshot") (save_exn off = save_exn m)

let () =
  test_paths ();
  test_mt32_sides ();
  test_dropped ();
  test_late_start ~midi:gm ~on:note_on ~off:note_off "GM";
  test_late_start ~midi:mt32 ~on:mt32_note_on ~off:mt32_note_off "MT-32";
  test_program "330h" ~make:mpu_machine ~program;
  test_program "SB Pro 2 DSP" ~make:dsp_machine ~program:dsp_program;
  Midi_machine_restore.test ();
  if !failed > 0 then begin
    Printf.eprintf "%d failed\n" !failed;
    exit 1
  end;
  print_endline "dos MIDI in the machine: all passed"
