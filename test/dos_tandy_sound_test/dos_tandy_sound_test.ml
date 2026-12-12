(* RFC 0008 stage 4b: the SN76496 in the machine (the chip on its own:
   test/dos_sn76496_test). Off unless asked; C0h and C1h write it and read
   FFh; it cannot share the machine with an SB16; a tone sounds at the
   chip's frequency and level; sound turned on late gives the samples it
   would have given from the start, and sound on or off gives the same
   snapshot; the chip follows the mouse as device record 1, and a record
   unknown, repeated or beside an SB16 is refused. *)

module C = Dos_snap_codec
module P = Dos_sn76496

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

let check_int name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %d (%Xh) want %d (%Xh)\n%!" name got got want want
  end

let cpu_hz = Dos_ports.speed_hz Dos_ports.pc_speed

(* CPU cycles per PIT tick at the PC's speed: [Dos_ports.speed] is
   abstract, the chip takes the number *)
let speed = cpu_hz / Dos_ports.pit_hz
let rate = Dos_audio.opl2_rate
let first_port = 0xC0
let second_port = 0xC1
let mixer_index = 0x224
let mixer_data = 0x225

let ports m = m.Dos_state.ports

let chip_of m =
  match Dos_ports.tandy_sound (ports m) with
  | Some c -> c
  | None -> failwith "no Tandy chip"

let chip_bytes c =
  let w = C.writer () in
  P.write_state w c;
  C.contents w

(* The bytes that write a register: a latch byte with the low four bits,
   then for a period the high six. *)
let latch reg v = 0x80 lor (reg lsl 4) lor (v land 0xF)
let tone voice period = [ latch (2 * voice) period; (period lsr 4) land 0x3F ]
let volume voice att = [ latch ((2 * voice) + 1) att ]
let noise control = [ latch 6 control ]

let save_exn m =
  match Dos_snapshot.save m with
  | Ok s -> s
  | Error e -> failwith (Dos_snapshot.save_error_to_string e)

let snapshot_header_len = String.length "OCAML-DOS-SNAPSHOT\000" + 8 + 32 + 16
let payload s = String.sub s snapshot_header_len (String.length s - snapshot_header_len)

(* [s] with its payload replaced and the checksum made again *)
let with_payload s p = String.sub s 0 (snapshot_header_len - 16) ^ Digest.string p ^ p

let samples b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))

let take p ~cycle =
  match Dos_ports.take_audio p ~cycle with
  | Some b -> samples b
  | None -> [||]

(* ---------- ports ---------- *)

let test_ports () =
  let m = Dos_machine.create ~tandy_sound:true () in
  let p = ports m in
  let want = P.create () in
  List.iter
    (fun (cycle, port, v) ->
      Dos_ports.set_now p cycle;
      Dos_ports.port_out p port v;
      P.write want ~tick:(P.ticks_by ~speed cycle) v)
    [ (100, first_port, 0x83); (900, second_port, 0x12); (5_000, first_port, 0x90);
      (77_777, second_port, 0xE5) ];
  check "C0h and C1h write the chip at the write's tick" (chip_bytes (chip_of m) = chip_bytes want);
  check_int "C0h reads FFh" (Dos_ports.port_in p first_port) 0xFF;
  check_int "C1h reads FFh" (Dos_ports.port_in p second_port) 0xFF;
  let plain = Dos_machine.create () in
  check "no chip unless asked" (Dos_ports.tandy_sound (ports plain) = None);
  Dos_ports.port_out (ports plain) first_port 0x90;
  check_int "without it C0h reads FFh" (Dos_ports.port_in (ports plain) first_port) 0xFF;
  let refused model =
    match Dos_machine.create ~tandy_sound:true ~sound_blaster:model () with
    | _ -> false
    | exception Invalid_argument _ -> true
  in
  check "with an SB16: refused" (refused Dos_sb.Sb16);
  check "with an SB 2.0: taken" (not (refused Dos_sb.Sb2));
  check "with an SB Pro 2: taken" (not (refused Dos_sb.Sb_pro2));
  let pro = Dos_machine.create ~tandy_sound:true ~sound_blaster:Dos_sb.Sb_pro2 () in
  Dos_ports.port_out (ports pro) first_port 0x90;
  let want = P.create () in
  P.write want ~tick:0 0x90;
  check "beside an SB Pro 2, C0h is the chip's" (chip_bytes (chip_of pro) = chip_bytes want)

(* ---------- sound ---------- *)

let level_of att = Float.to_int (Float.round (float_of_int P.channel_full *. (10. ** (-.float_of_int att /. 10.))))

(* Voice 0 at period 100h: a flip every 256 chip ticks, a chip tick being
   3/16 of a PIT tick. Over 0.1 s the level crosses its middle once per
   flip, plus or minus one at the ends. *)
let test_tone () =
  List.iter
    (fun att ->
      let m = Dos_machine.create ~tandy_sound:true () in
      let p = ports m in
      Dos_ports.start_audio p ~rate ~cycle:0;
      List.iter (Dos_ports.port_out p first_port) (tone 0 0x100 @ volume 0 att);
      let s = take p ~cycle:(cpu_hz / 10) in
      let high = level_of att in
      let at = Printf.sprintf "attenuation %d" att in
      check_int (at ^ ": the top") (Array.fold_left max min_int s) high;
      check_int (at ^ ": the bottom") (Array.fold_left min max_int s) 0;
      let crossings = ref 0 in
      for i = 1 to Array.length s - 1 do
        if (s.(i - 1) < high / 2) <> (s.(i) < high / 2) then incr crossings
      done;
      let flips = P.ticks_by ~speed (cpu_hz / 10) / 0x100 in
      check (Printf.sprintf "%s: %d crossings, want %d +-1" at !crossings flips) (abs (!crossings - flips) <= 1))
    [ 0; 2; 9 ]

(* The chip does not go through a Sound Blaster mixer: SB Pro 2 volumes
   at their lowest leave the tone as it was. *)
let test_no_mixer () =
  let tone_with mixer =
    let m = Dos_machine.create ~tandy_sound:true ~sound_blaster:Dos_sb.Sb_pro2 () in
    let p = ports m in
    List.iter (fun (i, v) -> Dos_ports.port_out p mixer_index i; Dos_ports.port_out p mixer_data v) mixer;
    Dos_ports.start_audio p ~rate ~cycle:0;
    List.iter (Dos_ports.port_out p first_port) (tone 2 0x0C0 @ volume 2 1);
    take p ~cycle:(cpu_hz / 20)
  in
  let plain = tone_with [] in
  check "the tone sounds" (Array.fold_left max 0 plain = level_of 1);
  check "master, voice and FM volumes at 0 leave it" (tone_with [ (0x22, 0x00); (0x04, 0x00); (0x26, 0x00) ] = plain)

(* Through the machine's own steps: a program sets voice 0 to period 100h
   with OUT C0h and C1h, then waits. *)
let test_program () =
  let mov_al v = "\xb0" ^ String.make 1 (Char.chr v) in
  let out_al port = "\xe6" ^ String.make 1 (Char.chr port) in
  let code =
    String.concat ""
      (List.map2 (fun v port -> mov_al v ^ out_al port) (tone 0 0x100 @ volume 0 0)
         [ first_port; first_port; second_port ])
    ^ "\xb9\x00\x40\xe2\xfe" (* mov cx,4000h; loop $ *)
    ^ "\xcd\x20"
  in
  let m = Dos_machine.create ~tandy_sound:true () in
  Dos_machine.load_com m code;
  Dos_machine.start_audio m ~rate;
  let n = ref 0 in
  while (not (Dos_machine.exited m)) && !n < 1_000_000 do
    ignore (Dos_machine.step m);
    incr n
  done;
  check "the program ends" (Dos_machine.exited m);
  let s = match Dos_machine.take_audio m with Some b -> samples b | None -> [||] in
  check_int "the tone's top" (Array.fold_left max 0 s) P.channel_full;
  let flips = ref 0 in
  for i = 1 to Array.length s - 1 do
    if (s.(i - 1) < P.channel_full / 2) <> (s.(i) < P.channel_full / 2) then incr flips
  done;
  let want = P.ticks_by ~speed (Cpu86.cycles (Dos_machine.cpu_of m)) / 0x100 in
  check (Printf.sprintf "it flips while the program waits: %d, want %d +-1" !flips want)
    (want > 10 && abs (!flips - want) <= 1)

(* A script of writes to both ports, at cycles drawn from [seed]: periods,
   volumes and every noise control, with data bytes on their own. *)
let script ~seed ~until =
  let st = Random.State.make [| seed |] in
  let rec go cycle acc =
    let cycle = cycle + 1 + Random.State.int st 20_000 in
    if cycle >= until then List.rev acc
    else
      let bytes =
        match Random.State.int st 5 with
        | 0 -> tone (Random.State.int st 3) (Random.State.int st 0x400)
        | 1 -> volume (Random.State.int st 4) (Random.State.int st 16)
        | 2 -> noise (Random.State.int st 8)
        | 3 -> [ Random.State.int st 0x80 ]
        | _ -> volume (Random.State.int st 3) (Random.State.int st 4)
      in
      let port = if Random.State.bool st then first_port else second_port in
      go cycle (List.rev_append (List.map (fun v -> (cycle, port, v)) bytes) acc)
  in
  go 0 []

(* The machine at [cycle]: the CPU's count and the port side's time
   together, as a step leaves them. *)
let advance m cycle =
  let cpu = Dos_machine.cpu_of m in
  Cpu86.load_state cpu { (Cpu86.save_state cpu) with Cpu86.saved_cycles = cycle };
  Dos_ports.set_now (ports m) cycle

let run m writes = List.iter (fun (cycle, port, v) -> advance m cycle; Dos_ports.port_out (ports m) port v) writes

let rec gcd a b = if b = 0 then a else gcd b (a mod b)

(* Sample [k] of a start at 0 starts at [late]: the first sample of a
   start there. *)
let k = rate / gcd cpu_hz rate
let late = k * cpu_hz / rate

let test_late_start () =
  check_int "the late start lies on the sample grid" (late * rate mod cpu_hz) 0;
  let until = (2 * late) + 12_345 in
  let writes = script ~seed:4 ~until in
  let before = List.filter (fun (c, _, _) -> c <= late) writes
  and after = List.filter (fun (c, _, _) -> c > late) writes in
  let machine () = Dos_machine.create ~tandy_sound:true () in
  (* from the start, taken after every write *)
  let early = machine () in
  let ep = ports early in
  Dos_ports.start_audio ep ~rate ~cycle:0;
  let taken = Buffer.create 65536 in
  List.iter
    (fun w ->
      run early [ w ];
      let cycle, _, _ = w in
      Array.iter (fun v -> Buffer.add_int16_le taken v) (take ep ~cycle))
    writes;
  Array.iter (fun v -> Buffer.add_int16_le taken v) (take ep ~cycle:until);
  let from_start = samples (Buffer.to_bytes taken) in
  (* from [late], taken once *)
  let later = machine () in
  let lp = ports later in
  run later before;
  let at_late = save_exn later in
  Dos_ports.start_audio lp ~rate ~cycle:late;
  (* up to the first write after the start, nothing but sound changes *)
  let first_after = match after with (c, _, _) :: _ -> c | [] -> until in
  let heard = take lp ~cycle:first_after in
  let listened = save_exn later in
  run later after;
  let from_late = Array.append heard (take lp ~cycle:until) in
  (* never *)
  let off = machine () in
  run off before;
  check "sound off: the same snapshot at the late start" (save_exn off = at_late);
  check "listening until the next write leaves the chip" (save_exn off = listened);
  run off after;
  check "the voices sound" (Array.length (Array.of_list (List.sort_uniq compare (Array.to_list from_start))) > 20);
  check_int "samples from the late start" (Array.length from_late) (Array.length from_start - k);
  check "turned on late: the samples a start at 0 gives from there"
    (from_late = Array.sub from_start k (Array.length from_start - k));
  let saved = save_exn off in
  check "sound on from the start or off: the same snapshot" (save_exn early = saved);
  check "sound on late or off: the same snapshot" (save_exn later = saved)

(* After a day of silence the listener's copy starts where the chip would
   be: pulled by arithmetic, not walked a day of ticks (that would take
   minutes). The first sample is the chip's level when no tick inside it
   changes the level. *)
let test_day_late () =
  let day = 86_400 * cpu_hz in
  let m = Dos_machine.create ~tandy_sound:true () in
  let p = ports m in
  List.iter (Dos_ports.port_out p first_port) (tone 1 0x0FF @ volume 1 0 @ noise 7 @ volume 3 0);
  Dos_ports.start_audio p ~rate ~cycle:day;
  let s = take p ~cycle:(day + (cpu_hz / 20)) in
  let at cycle =
    let c = P.copy (chip_of m) in
    P.pull c ~tick:(P.ticks_by ~speed cycle);
    P.level c
  in
  let first = at day in
  check "a day later: the chip's level holds over the first sample" (first = at (day + (cpu_hz / rate)));
  check "a day later: the chip sounds" (first > 0);
  check_int "a day later: the first sample" s.(0) first

(* ---------- snapshot ---------- *)

let restore_exn s =
  match Dos_snapshot.restore s with
  | Ok m -> m
  | Error e -> failwith (Dos_snapshot.error_to_string e)

(* A tag no device takes: tags rise from 1, so the last byte value stays
   free, and a record under it is refused as unknown, not misread. *)
let unknown_tag = "\xFF"

let corrupt s = match Dos_snapshot.restore s with Error (Dos_snapshot.Corrupt _) -> true | Ok _ | Error _ -> false

let test_snapshot () =
  let writes = script ~seed:76 ~until:2_000_000 in
  let m = Dos_machine.create ~tandy_sound:true () in
  run m writes;
  let plain = Dos_machine.create () in
  run plain writes;
  let s = save_exn m and none = save_exn plain in
  let record = chip_bytes (chip_of m) in
  check "the chip follows the card-less payload as record 1" (payload s = payload none ^ "\001" ^ record);
  let r = restore_exn s in
  check "restored: the same chip" (chip_bytes (chip_of r) = record);
  check "saved again: the same bytes" (save_exn r = s);
  check "a card-less save restores without the chip" (Dos_ports.tandy_sound (ports (restore_exn none)) = None);
  (* the restored chip keeps its ticks: both sound the same from here *)
  let more = List.map (fun (c, p, v) -> (c + 2_000_000, p, v)) (script ~seed:77 ~until:600_000) in
  let sound m =
    Dos_ports.start_audio (ports m) ~rate ~cycle:2_000_000;
    run m more;
    take (ports m) ~cycle:2_700_000
  in
  check "restored: the same samples after" (sound r = sound m);
  check "a tag no device takes is unknown" (corrupt (with_payload none (payload none ^ unknown_tag)));
  check "record 0 is unknown" (corrupt (with_payload none (payload none ^ "\000")));
  check "record 1 twice is refused" (corrupt (with_payload s (payload s ^ "\001" ^ record)));
  check "a cut record is refused"
    (corrupt (with_payload s (String.sub (payload s) 0 (String.length (payload s) - 1))));
  (* machines at cycle 0, with a chip written at tick 0 *)
  let at_zero = P.create () in
  P.write at_zero ~tick:0 0x90;
  let record0 = chip_bytes at_zero in
  let with_card model = save_exn (Dos_machine.create ~sound_blaster:model ()) in
  let sb16 = with_card Dos_sb.Sb16 and pro = with_card Dos_sb.Sb_pro2 in
  check "beside an SB16: refused" (corrupt (with_payload sb16 (payload sb16 ^ "\001" ^ record0)));
  let pro_chip = restore_exn (with_payload pro (payload pro ^ "\001" ^ record0)) in
  check "beside an SB Pro 2: restored" (chip_bytes (chip_of pro_chip) = record0);
  let both = Dos_machine.create ~sound_blaster:Dos_sb.Sb16 () in
  Dos_ports.plug_tandy_sound (ports both) (Some (P.create ()));
  check "an SB16 machine with the chip plugged is not saved"
    (match Dos_snapshot.save both with Error _ -> true | Ok _ -> false);
  (* a chip that has counted past the machine's time cannot count on *)
  let ahead = P.create () in
  P.pull ahead ~tick:1_000_000_000_000;
  check "a chip ahead of the machine is refused"
    (corrupt (with_payload none (payload none ^ "\001" ^ chip_bytes ahead)));
  let early = Dos_machine.create () in
  Dos_ports.plug_tandy_sound (ports early) (Some ahead);
  check "a machine with a chip ahead of it is not saved"
    (match Dos_snapshot.save early with Error _ -> true | Ok _ -> false);
  let on = Dos_machine.create () in
  Dos_ports.start_audio (ports on) ~rate ~cycle:0;
  check "no plugging once sound is on"
    (match Dos_ports.plug_tandy_sound (ports on) (Some (P.create ())) with
     | () -> false
     | exception Invalid_argument _ -> true)

let () =
  test_ports ();
  test_tone ();
  test_no_mixer ();
  test_program ();
  test_late_start ();
  test_day_late ();
  test_snapshot ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_string "dos tandy sound: all passed\n"
