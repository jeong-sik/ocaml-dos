(* RFC 0006 stage 5: the OPL2 through the machine's ports. A COM program
   keys a tone through 388h/389h; the samples are checked for the tone,
   for being the same however often the host takes them, for a write
   being heard only from its own cycle on, and for the synthesizer
   staying out of the machine's state and its snapshot. *)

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

let w16 n = Printf.sprintf "%c%c" (Char.chr (n land 0xff)) (Char.chr ((n lsr 8) land 0xff))
let byte v = String.make 1 (Char.chr v)

(* DX holds 388h: mov al,reg; out dx,al; inc dx; mov al,v; out dx,al; dec dx *)
let opl reg v = "\xb0" ^ byte reg ^ "\xee\x42\xb0" ^ byte v ^ "\xee\x4a"
let wait = "\xb9\xff\xff\xe2\xfe"           (* mov cx,0FFFFh; loop $ *)

(* Channel 0's first operator alone: sine, full volume, instant attack,
   held, fast release; F-number 244h, block 4: 440.0 Hz. *)
let fnum = 0x244
let block = 4
let key_on = 0x20 lor (block lsl 2) lor (fnum lsr 8)
let key_off = key_on land 0x1F

let voice =
  [ (0x20, 0x21); (0x40, 0x00); (0x60, 0xF0); (0x80, 0x0F); (0xC0, 0x01); (0xA0, fnum land 0xFF) ]

let program =
  "\xba" ^ w16 0x388                        (* mov dx,388h *)
  ^ String.concat "" (List.map (fun (r, v) -> opl r v) voice)
  ^ opl 0xB0 key_on ^ wait ^ wait
  ^ opl 0xB0 key_off ^ wait
  ^ "\xcd\x20"

let rate = Dos_audio.opl2_rate
let budget = 2_000_000

let machine () =
  let m = Dos_machine.create () in
  Dos_machine.load_com m program;
  m

let play ?(every = 0) ?(audio = true) () =
  let m = machine () in
  if audio then Dos_machine.start_audio m ~rate;
  let buf = Buffer.create 65536 in
  let take () = Option.iter (Buffer.add_bytes buf) (Dos_machine.take_audio m) in
  let n = ref 0 in
  while (not (Dos_machine.exited m)) && !n < budget do
    ignore (Dos_machine.step m);
    incr n;
    if every > 0 && !n mod every = 0 then take ()
  done;
  take ();
  (m, Buffer.to_bytes buf)

let samples b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))

let crossings s ~from ~len =
  let c = ref 0 in
  for i = from + 1 to min (Array.length s - 1) (from + len - 1) do
    if s.(i - 1) < 0 <> (s.(i) < 0) then incr c
  done;
  !c

let first_sound s =
  let rec go i = if i >= Array.length s || s.(i) <> 0 then i else go (i + 1) in
  go 0

let test_tone () =
  let m, b = play () in
  check "the program ends" (Dos_machine.exited m);
  let s = samples b in
  let start = first_sound s in
  check "the OPL2 sounds" (start < Array.length s);
  (* 440 Hz for 0.05 s: 44 zero crossings *)
  let window = rate / 20 in
  let want = 2 * fnum * (1 lsl block) * window / (1 lsl 20) in
  let c = crossings s ~from:start ~len:window in
  check (Printf.sprintf "440 Hz for 0.05 s: %d crossings, want %d +-1" c want) (abs (c - want) <= 1);
  check "loud" (Array.exists (fun v -> abs v > 1500) s);
  checki "released by the end" s.(Array.length s - 1) 0;
  checki "nothing clipped" (Option.value ~default:(-1) (Dos_machine.audio_clipped m)) 0

let test_split () =
  let _, once = play () in
  let _, again = play () in
  let _, eager = play ~every:1 () in
  let _, some = play ~every:777 () in
  check "the same program, the same samples" (Bytes.equal once again);
  check "taking once = taking every step" (Bytes.equal once eager);
  check "taking every 777 steps" (Bytes.equal once some)

(* A write is heard only after its cycle: 389h renders up to it before
   the register changes. *)
let test_write_cycle () =
  let fm_cycles = Dos_audio.opl2_pit_ticks * (Dos_ports.speed_hz Dos_ports.pc_speed / Dos_ports.pit_hz) in
  List.iter
    (fun tick ->
      let m = Dos_machine.create () in
      let p = m.Dos_state.ports in
      let write r v = Dos_ports.port_out p 0x388 r; Dos_ports.port_out p 0x389 v in
      Dos_ports.start_audio p ~rate ~cycle:0;
      List.iter (fun (r, v) -> write r v) voice;
      Dos_ports.set_now p ((tick * fm_cycles) + (fm_cycles / 2));
      write 0xB0 key_on;
      let until = (tick + 1000) * fm_cycles in
      let s = samples (Option.value ~default:Bytes.empty (Dos_ports.take_audio p ~cycle:until)) in
      (* A mixer sample is 95.9998 cycles, a chip tick 96: sample i holds
         tick i. Tick [tick + 1] is the first to see the key: it starts
         the attack and puts out the envelope it had, silence; tick
         [tick + 2] sounds. *)
      let at = first_sound s in
      check (Printf.sprintf "key-on in tick %d heard from sample %d" tick at) (at = tick + 2))
    [ 100; 1000; 4000 ]

(* Sound is an observer: the same path and the same snapshot with it off. *)
let mid_note = 5000

let at_mid_note ~audio =
  let m = machine () in
  if audio then Dos_machine.start_audio m ~rate;
  for _ = 1 to mid_note do ignore (Dos_machine.step m) done;
  m

let save m =
  match Dos_snapshot.save m with
  | Ok s -> s
  | Error e ->
    check ("save: " ^ Dos_snapshot.save_error_to_string e) false;
    ""

let test_snapshot () =
  checki "snapshot format" Dos_snapshot.format_version 45;
  let on = at_mid_note ~audio:true and off = at_mid_note ~audio:false in
  (* taking samples renders to the CPU's cycle and leaves the machine *)
  check "sound so far" (Option.is_some (Dos_machine.take_audio on));
  checki "same cycles" (Cpu86.cycles (Dos_machine.cpu_of on)) (Cpu86.cycles (Dos_machine.cpu_of off));
  let saved = save on in
  check "the same snapshot with sound on and off" (String.equal saved (save off));
  match Dos_snapshot.restore saved with
  | Error e -> check ("restore: " ^ Dos_snapshot.error_to_string e) false
  | Ok r ->
    (* the restored chip has the key bit set and a new, silent synthesizer:
       the held note waits for its next key-on *)
    Dos_machine.start_audio r ~rate;
    for _ = 1 to 2000 do ignore (Dos_machine.step r) done;
    let held = samples (Option.value ~default:Bytes.empty (Dos_machine.take_audio r)) in
    check "a held note is silent after restore" (Array.length held > 0 && Array.for_all (fun v -> v = 0) held);
    let p = r.Dos_state.ports in
    let write v = Dos_ports.port_out p 0x388 0xB0; Dos_ports.port_out p 0x389 v in
    write key_off;
    write key_on;
    for _ = 1 to 2000 do ignore (Dos_machine.step r) done;
    let keyed = samples (Option.value ~default:Bytes.empty (Dos_machine.take_audio r)) in
    check "key-on after restore sounds" (Array.exists (fun v -> abs v > 1500) keyed)

(* The speaker and the OPL2 at once: channel 2 square wave on the speaker,
   a new count written while it counts (it loads at the end of the half
   period), a wait past that point, a write to 389h, a wait. Rendering
   sound reads channel 2 at cycles the machine has not read it at; the
   counter must come out of that as it went in. *)
let speaker_and_opl =
  "\xb0\xb6\xe6\x43"                       (* mov al,0B6h; out 43h,al *)
  ^ "\xb8" ^ w16 1193 ^ "\xe6\x42\x88\xe0\xe6\x42" (* count 1193 *)
  ^ "\xe4\x61\x0c\x03\xe6\x61"             (* in al,61h; or al,3; out 61h,al *)
  ^ "\xb9\x40\x00\xe2\xfe"                 (* mov cx,64; loop $ *)
  ^ "\xb8" ^ w16 4000 ^ "\xe6\x42\x88\xe0\xe6\x42" (* count 4000 while counting *)
  ^ "\xb9\x00\x02\xe2\xfe"                 (* mov cx,200h; loop $: past the reload *)
  ^ "\xba" ^ w16 0x388 ^ opl 0x20 0x01         (* one 389h write *)
  ^ wait ^ "\xcd\x20"

let test_speaker_snapshot () =
  let run ~audio ~take steps =
    let m = Dos_machine.create () in
    Dos_machine.load_com m speaker_and_opl;
    if audio then Dos_machine.start_audio m ~rate;
    for _ = 1 to steps do ignore (Dos_machine.step m) done;
    if take then ignore (Dos_machine.take_audio m);
    m
  in
  List.iter
    (fun steps ->
      let off = save (run ~audio:false ~take:false steps) in
      List.iter
        (fun take ->
          let on = save (run ~audio:true ~take steps) in
          check
            (Printf.sprintf "speaker and OPL2, %d steps%s: the same snapshot with sound on and off" steps
               (if take then ", samples taken" else ""))
            (String.equal on off))
        [ false; true ])
    [ 300; 700; 1500 ]

let () =
  test_tone ();
  test_split ();
  test_write_cycle ();
  test_snapshot ();
  test_speaker_snapshot ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_endline "dos audio OPL2: all passed"
