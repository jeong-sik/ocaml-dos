(* RFC 0008 stage 5b: the parallel-port DACs in the machine (the devices
   on their own: test/dos_lpt_dac_test). Off unless asked; 378h-37Ah
   reach the DAC and the BDA names LPT1; a Covox sounds from its write, a
   Disney from its drains; sound turned on late gives the samples it would
   have given from the start, and sound on or off gives the same
   snapshot; the DAC follows the Tandy chip as device record 2. *)

module C = Dos_snap_codec
module L = Dos_lpt_dac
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
let rate = Dos_audio.opl2_rate
let data_port = 0x378
let status_port = 0x379
let control_port = 0x37A
let bda_lpt1 = 0x408
let bda_equipment = 0x410
let full = 0x40
let pin_low = 0x0C
let pin_high = 0x04

let ports m = m.Dos_state.ports

let dac_of m =
  match Dos_ports.lpt_dac (ports m) with
  | Some d -> d
  | None -> failwith "no DAC"

let dac_bytes d =
  let w = C.writer () in
  L.write_state w d;
  C.contents w

let chip_bytes c =
  let w = C.writer () in
  P.write_state w c;
  C.contents w

let level v = Dos_audio.sb_level ((v - 0x80) lsl 8)

let save_exn m =
  match Dos_snapshot.save m with
  | Ok s -> s
  | Error e -> failwith (Dos_snapshot.save_error_to_string e)

let restore_exn s =
  match Dos_snapshot.restore s with
  | Ok m -> m
  | Error e -> failwith (Dos_snapshot.error_to_string e)

let snapshot_header_len = String.length "OCAML-DOS-SNAPSHOT\000" + 8 + 32 + 16
let payload s = String.sub s snapshot_header_len (String.length s - snapshot_header_len)
let with_payload s p = String.sub s 0 (snapshot_header_len - 16) ^ Digest.string p ^ p
(* A tag no device takes: tags rise from 1, so the last byte value stays
   free, and a record under it is refused as unknown, not misread. *)
let unknown_tag = "\xFF"

let corrupt s = match Dos_snapshot.restore s with Error (Dos_snapshot.Corrupt _) -> true | Ok _ | Error _ -> false

let samples b = Array.init (Bytes.length b / 2) (fun i -> Bytes.get_int16_le b (2 * i))

let take p ~cycle =
  match Dos_ports.take_audio p ~cycle with
  | Some b -> samples b
  | None -> [||]

(* The machine at [cycle]: the CPU's count and the port side's time
   together, as a step leaves them. *)
let advance m cycle =
  let cpu = Dos_machine.cpu_of m in
  Cpu86.load_state cpu { (Cpu86.save_state cpu) with Cpu86.saved_cycles = cycle };
  Dos_ports.set_now (ports m) cycle

let run m writes = List.iter (fun (cycle, port, v) -> advance m cycle; Dos_ports.port_out (ports m) port v) writes

(* the levels that hold over whole samples, runs merged, in order *)
let plateaus s ~levels =
  Array.fold_left
    (fun acc v ->
      if List.mem v levels then match acc with x :: _ when x = v -> acc | _ -> v :: acc else acc)
    [] s
  |> List.rev

let drain_cycle k = L.drain_cycle ~cpu_hz k

(* ---------- ports ---------- *)

let test_ports () =
  let plain = Dos_machine.create () in
  let pp = ports plain in
  List.iter
    (fun port -> check_int (Printf.sprintf "no DAC: %Xh reads FFh" port) (Dos_ports.port_in pp port) 0xFF)
    [ data_port; status_port; control_port ];
  check_int "no DAC: the BDA names no LPT1" (Bytes.get_uint16_le plain.Dos_state.mem bda_lpt1) 0;
  let m = Dos_machine.create ~lpt_dac:L.Covox () in
  let p = ports m in
  check_int "the BDA names LPT1 at 378h" (Bytes.get_uint16_le m.Dos_state.mem bda_lpt1) data_port;
  check_int "the equipment word as before"
    (Bytes.get_uint16_le m.Dos_state.mem bda_equipment)
    (Bytes.get_uint16_le plain.Dos_state.mem bda_equipment);
  check_int "378h at power-on" (Dos_ports.port_in p data_port) 0x80;
  check_int "37Ah at power-on" (Dos_ports.port_in p control_port) pin_low;
  Dos_ports.port_out p data_port 0x5A;
  Dos_ports.port_out p control_port pin_high;
  Dos_ports.port_out p status_port 0xFF;
  check_int "378h reads the byte" (Dos_ports.port_in p data_port) 0x5A;
  check_int "37Ah reads the byte" (Dos_ports.port_in p control_port) pin_high;
  check_int "379h: a Covox has no status" (Dos_ports.port_in p status_port) 0;
  let dss = Dos_machine.create ~lpt_dac:L.Disney ~sound_blaster:Dos_sb.Sb16 ~tandy_sound:false () in
  let p = ports dss in
  for i = 1 to 15 do
    Dos_ports.port_out p data_port i;
    Dos_ports.port_out p control_port pin_low;
    Dos_ports.port_out p control_port pin_high
  done;
  check_int "fifteen strobes at once: full" (Dos_ports.port_in p status_port) full;
  advance dss (drain_cycle 1 - 1);
  check_int "a cycle before the first drain: full" (Dos_ports.port_in p status_port) full;
  advance dss (drain_cycle 1);
  check_int "at the first drain: room" (Dos_ports.port_in p status_port) 0;
  check "beside an SB 2.0 and the Tandy chip" (Option.is_some (Dos_ports.lpt_dac (ports (Dos_machine.create ~lpt_dac:L.Covox ~tandy_sound:true ~sound_blaster:Dos_sb.Sb2 ()))))

(* ---------- sound ---------- *)

let test_covox_sound () =
  let m = Dos_machine.create ~lpt_dac:L.Covox () in
  let p = ports m in
  Dos_ports.start_audio p ~rate ~cycle:0;
  run m [ (10_000, data_port, 0xFF); (20_000, data_port, 0x00); (30_000, data_port, 0xC0) ];
  let s = take p ~cycle:40_000 in
  let levels = [ 0; level 0xFF; level 0x00; level 0xC0 ] in
  check "silent, then each byte from its write" (plateaus s ~levels = levels);
  check_int "FFh: an 8-bit SB sample's level" (level 0xFF) (Dos_audio.sb_level 0x7F00)

let test_disney_sound () =
  let m = Dos_machine.create ~lpt_dac:L.Disney () in
  let p = ports m in
  Dos_ports.start_audio p ~rate ~cycle:0;
  List.iter (fun v -> List.iter (fun (port, b) -> Dos_ports.port_out p port b)
                [ (data_port, v); (control_port, pin_low); (control_port, pin_high) ]) [ 0xC0; 0x40 ];
  let s = take p ~cycle:(drain_cycle 10) in
  check "silent, then a drain of C0h, then 40h held" (plateaus s ~levels:[ 0; level 0xC0; level 0x40 ] = [ 0; level 0xC0; level 0x40 ]);
  let whole = Array.fold_left (fun n v -> if v = level 0xC0 then n + 1 else n) 0 s in
  check (Printf.sprintf "C0h holds one drain: %d whole samples, 6 or 7" whole) (whole = 6 || whole = 7);
  let first = ref 0 in
  while s.(!first) = 0 do incr first done;
  let from = !first * cpu_hz / rate and until = (!first + 1) * cpu_hz / rate in
  check "the first sound is the sample holding the first drain" (from < drain_cycle 1 && drain_cycle 1 < until)

(* A script of writes: data bytes, strobes and other control bytes, at
   cycles drawn from [seed]. *)
let script ~seed ~until =
  let st = Random.State.make [| seed |] in
  let rec go cycle acc =
    let cycle = cycle + 1 + Random.State.int st 3_000 in
    if cycle >= until then List.rev acc
    else
      let writes =
        match Random.State.int st 4 with
        | 0 -> [ (control_port, Random.State.int st 256) ]
        | 1 -> [ (data_port, Random.State.int st 256) ]
        | _ ->
          List.concat
            (List.init (1 + Random.State.int st 6) (fun _ ->
                 [ (data_port, Random.State.int st 256); (control_port, pin_low); (control_port, pin_high) ]))
      in
      go cycle (List.rev_append (List.map (fun (port, v) -> (cycle, port, v)) writes) acc)
  in
  go 0 []

let rec gcd a b = if b = 0 then a else gcd b (a mod b)
let k = rate / gcd cpu_hz rate
let late = k * cpu_hz / rate

let test_late_start ?(reads = true) kind name =
  let seed = Hashtbl.hash name in
  let name = if reads then name else name ^ " without status reads" in
  let until = (2 * late) + 12_345 in
  let writes = script ~seed ~until in
  let before = List.filter (fun (c, _, _) -> c <= late) writes
  and after = List.filter (fun (c, _, _) -> c > late) writes in
  let machine () = Dos_machine.create ~lpt_dac:kind () in
  let early = machine () in
  let ep = ports early in
  Dos_ports.start_audio ep ~rate ~cycle:0;
  let taken = Buffer.create 65536 in
  List.iter
    (fun ((cycle, _, _) as w) ->
      run early [ w ];
      Array.iter (fun v -> Buffer.add_int16_le taken v) (take ep ~cycle);
      (* a status read pulls the machine's FIFO, never the listener's *)
      if reads then ignore (Dos_ports.port_in ep status_port))
    writes;
  Array.iter (fun v -> Buffer.add_int16_le taken v) (take ep ~cycle:until);
  let from_start = samples (Buffer.to_bytes taken) in
  let later = machine () in
  let lp = ports later in
  let read_status m =
    List.iter (fun w -> run m [ w ]; if reads then ignore (Dos_ports.port_in (ports m) status_port))
  in
  read_status later before;
  let at_late = save_exn later in
  Dos_ports.start_audio lp ~rate ~cycle:late;
  let first_after = match after with (c, _, _) :: _ -> c | [] -> until in
  let heard = take lp ~cycle:first_after in
  let listened = save_exn later in
  read_status later after;
  let from_late = Array.append heard (take lp ~cycle:until) in
  let off = machine () in
  read_status off before;
  check (name ^ ": sound off, the same snapshot at the late start") (save_exn off = at_late);
  check (name ^ ": listening until the next write leaves the DAC") (save_exn off = listened);
  read_status off after;
  check (name ^ ": the DAC sounds") (List.length (List.sort_uniq compare (Array.to_list from_start)) > 20);
  check_int (name ^ ": samples from the late start") (Array.length from_late) (Array.length from_start - k);
  check (name ^ ": turned on late, the samples a start at 0 gives from there")
    (from_late = Array.sub from_start k (Array.length from_start - k));
  let saved = save_exn off in
  check (name ^ ": sound on from the start or off, the same snapshot") (save_exn early = saved);
  check (name ^ ": sound on late or off, the same snapshot") (save_exn later = saved);
  from_start

(* ---------- snapshot ---------- *)

let test_snapshot () =
  let writes = script ~seed:2 ~until:400_000 in
  let m = Dos_machine.create ~lpt_dac:L.Disney ~tandy_sound:true () in
  run m (writes @ [ (400_000, 0xC0, 0x9A) ]);
  ignore (Dos_ports.port_in (ports m) status_port);
  let plain = Dos_machine.create () in
  run plain (writes @ [ (400_000, 0xC0, 0x9A) ]);
  let s = save_exn m and none = save_exn plain in
  let chip = match Dos_ports.tandy_sound (ports m) with Some c -> c | None -> failwith "no chip" in
  let record = dac_bytes (dac_of m) and tandy = chip_bytes chip in
  (* the BDA word is in RAM: the plain machine gets it written to compare *)
  Bytes.set_uint16_le plain.Dos_state.mem bda_lpt1 data_port;
  let none_bda = save_exn plain in
  check "the DAC follows the Tandy chip as record 2"
    (payload s = payload none_bda ^ "\001" ^ tandy ^ "\002" ^ record);
  let r = restore_exn s in
  check "restored: the same DAC" (dac_bytes (dac_of r) = record);
  check "saved again: the same bytes" (save_exn r = s);
  let more = List.map (fun (c, p, v) -> (c + 400_000, p, v)) (script ~seed:3 ~until:300_000) in
  let sound m =
    Dos_ports.start_audio (ports m) ~rate ~cycle:400_000;
    run m more;
    take (ports m) ~cycle:800_000
  in
  check "restored: the same samples after" (sound r = sound m);
  check "record 2 before record 1 is refused"
    (corrupt (with_payload s (payload none_bda ^ "\002" ^ record ^ "\001" ^ tandy)));
  check "record 2 twice is refused" (corrupt (with_payload s (payload s ^ "\002" ^ record)));
  check "a tag no device takes is unknown" (corrupt (with_payload none (payload none ^ unknown_tag)));
  let ahead = L.create L.Disney in
  L.pull ahead ~drain:1_000_000_000;
  check "a FIFO drained past the machine's time is refused"
    (corrupt (with_payload none (payload none ^ "\002" ^ dac_bytes ahead)));
  let early = Dos_machine.create () in
  Dos_ports.plug_lpt_dac (ports early) (Some ahead);
  check "a machine with a FIFO ahead of it is not saved"
    (match Dos_snapshot.save early with Error _ -> true | Ok _ -> false);
  let covox = Dos_machine.create ~lpt_dac:L.Covox () in
  check "a Covox saved and restored" (dac_bytes (dac_of (restore_exn (save_exn covox))) = dac_bytes (dac_of covox));
  let on = Dos_machine.create () in
  Dos_ports.start_audio (ports on) ~rate ~cycle:0;
  check "no plugging once sound is on"
    (match Dos_ports.plug_lpt_dac (ports on) (Some (L.create L.Covox)) with
     | () -> false
     | exception Invalid_argument _ -> true)

(* Through the machine's own steps: a program writes FFh to 378h, waits,
   then 00h. *)
let test_program () =
  let w16 n = String.init 2 (fun i -> Char.chr ((n lsr (8 * i)) land 0xFF)) in
  let out v = "\xb0" ^ String.make 1 (Char.chr v) ^ "\xee" (* mov al,v; out dx,al *) in
  let wait = "\xb9\x00\x10\xe2\xfe" (* mov cx,1000h; loop $ *) in
  let code = "\xba" ^ w16 data_port ^ out 0xFF ^ wait ^ out 0x00 ^ wait ^ "\xcd\x20" in
  let m = Dos_machine.create ~lpt_dac:L.Covox () in
  Dos_machine.load_com m code;
  Dos_machine.start_audio m ~rate;
  let n = ref 0 in
  while (not (Dos_machine.exited m)) && !n < 1_000_000 do
    ignore (Dos_machine.step m);
    incr n
  done;
  check "the program ends" (Dos_machine.exited m);
  let s = match Dos_machine.take_audio m with Some b -> samples b | None -> [||] in
  check "FFh, then 00h" (plateaus s ~levels:[ level 0xFF; level 0x00 ] = [ level 0xFF; level 0x00 ])

let () =
  test_ports ();
  test_covox_sound ();
  test_disney_sound ();
  let with_reads = test_late_start L.Disney "Disney" in
  let without = test_late_start ~reads:false L.Disney "Disney" in
  check "status reads leave the samples" (with_reads = without);
  ignore (test_late_start L.Covox "Covox");
  test_snapshot ();
  test_program ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_string "dos lpt dac machine: all passed\n"
