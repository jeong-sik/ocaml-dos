(* RFC 0008 stage 6b: one GF1 voice on its own. Its registers' bits, the
   sample spacing a frequency control gives, each way a counter meets its
   limit (stop, loop, both ways, down, rollover), when the flags rise, the
   volume ramp's rates, the levels the volume and pan give, interpolation,
   16-bit addressing, that running in jumps equals stepping frame by
   frame, and the voice record. *)

module C = Dos_snap_codec
module V = Dos_gus_voice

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

(* control bits *)
let stopped = 0x01
let stop = 0x02
let data16 = 0x04
let rollover = 0x04
let loop = 0x08
let both_ways = 0x10
let irq = 0x20
let down = 0x40
let pending = 0x80

(* positions count 1/512 of a sample *)
let sample = 512
let one = 0x0400 (* 01h for one sample a frame *)
let full = 4095

let set_pos v ~high ~low p =
  V.write v high (p lsr 16);
  V.write v low (p land 0xFFFF)

let set_start v p = set_pos v ~high:V.Start_high ~low:V.Start_low p
let set_end v p = set_pos v ~high:V.End_high ~low:V.End_low p
let set_at v p = set_pos v ~high:V.Position_high ~low:V.Position_low p
let pos v = (V.read v V.Position_high lsl 16) lor V.read v V.Position_low
let wave_control v b = V.write v V.Wave_control (b lsl 8)
let volume_control v b = V.write v V.Volume_control (b lsl 8)
let wave_state v = V.read v V.Wave_control lsr 8
let volume_state v = V.read v V.Volume_control lsr 8
let set_volume v x = V.write v V.Volume (x lsl 4)
let volume v = V.read v V.Volume lsr 4
let byte_reg v r b = V.write v r (b lsl 8)

let steps v n = for _ = 1 to n do V.step v done

(* a voice playing forward from [at] to [until] (samples) at [f], its volume
   still at [vol] *)
let playing ?(control = 0) ?(f = one) ?(vol = full) ?(pan = 0) ~at ~until () =
  let v = V.create () in
  set_start v 0;
  set_end v (until * sample);
  set_at v (at * sample);
  V.write v V.Frequency f;
  set_volume v vol;
  byte_reg v V.Pan pan;
  wave_control v control;
  volume_control v stopped;
  v

let test_registers () =
  let v = V.create () in
  check_int "power-on: the wave stopped" (wave_state v) stopped;
  check_int "power-on: the volume stopped" (volume_state v) stopped;
  check_int "power-on: pan in the middle" (V.read v V.Pan) 0x0700;
  check_int "power-on: volume 0" (V.read v V.Volume) 0;
  V.write v V.Start_high 0xFFFF;
  check_int "the high word keeps bits 12-0" (V.read v V.Start_high) 0x1FFF;
  V.write v V.Start_low 0xABCD;
  check_int "the low word is whole" (V.read v V.Start_low) 0xABCD;
  V.write v V.End_high 0x0123;
  V.write v V.End_low 0x4567;
  check_int "end high" (V.read v V.End_high) 0x0123;
  check_int "end low" (V.read v V.End_low) 0x4567;
  V.write v V.Volume 0xFFFF;
  check_int "volume: bits 15-4" (V.read v V.Volume) 0xFFF0;
  V.write v V.Volume 0x1234;
  check_int "volume 123h" (V.read v V.Volume) 0x1230;
  V.write v V.Ramp_rate 0x3FAA;
  check_int "8-bit: the high byte" (V.read v V.Ramp_rate) 0x3F00;
  V.write v V.Ramp_start 0x1000;
  V.write v V.Ramp_end 0xF000;
  check_int "ramp start" (V.read v V.Ramp_start) 0x1000;
  check_int "ramp end" (V.read v V.Ramp_end) 0xF000;
  V.write v V.Pan 0x1F00;
  check_int "pan: bits 3-0" (V.read v V.Pan) 0x0F00;
  V.write v V.Frequency 0xFFFF;
  check_int "frequency" (V.read v V.Frequency) 0xFFFF;
  wave_control v (pending lor irq lor stopped);
  check "bits 7 and 5 raise the flag" (V.wave_irq v);
  check_int "and it reads in bit 7" (wave_state v) (pending lor irq lor stopped);
  wave_control v (pending lor stopped);
  check "bit 7 alone takes it down" (not (V.wave_irq v));
  check_int "and reads no bit 7" (wave_state v) stopped;
  volume_control v (pending lor irq);
  check "the volume flag" (V.volume_irq v);
  wave_control v (pending lor irq);
  V.clear_irqs v;
  check "clear_irqs: both down" ((not (V.wave_irq v)) && not (V.volume_irq v));
  check "0Eh is not a voice register" (V.register 0x0E = None);
  check "0Dh is" (V.register 0x0D = Some V.Volume_control);
  check "00h is" (V.register 0x00 = Some V.Wave_control)

let test_spacing () =
  let at f = let v = playing ~f ~at:0 ~until:1000 () in steps v 10; pos v in
  check_int "one sample a frame" (at one) (10 * sample);
  check_int "0200h: half" (at 0x0200) (5 * sample);
  check_int "0800h: two" (at 0x0800) (20 * sample);
  check_int "bit 0 is not used" (at 0x0401) (10 * sample);
  check_int "0002h: 1/512" (at 0x0002) 10;
  check_int "FFFEh: 63 and 511/512" (at 0xFFFE) (10 * 0x7FFF);
  let v = playing ~control:stop ~at:3 ~until:1000 () in
  steps v 5;
  check_int "bit 1 holds it" (pos v) (3 * sample);
  let v = playing ~control:stopped ~at:3 ~until:1000 () in
  steps v 5;
  check_int "bit 0 holds it" (pos v) (3 * sample)

let test_limits () =
  (* stop at the end, the overshoot dropped *)
  let v = playing ~control:irq ~f:(3 * one) ~at:0 ~until:10 () in
  check "the flag is 4 frames off" (V.frames_to_irq v = Some 4);
  steps v 3;
  check "not yet" (not (V.wave_irq v));
  check_int "9 samples in" (pos v) (9 * sample);
  V.step v;
  check "the flag at the end" (V.wave_irq v);
  check_int "stopped there" (pos v) (10 * sample);
  check_int "with bit 0 set" (wave_state v) (pending lor irq lor stopped);
  check "no flag to come" (V.frames_to_irq v = None);
  steps v 3;
  check_int "and stays" (pos v) (10 * sample);
  let v = playing ~f:(3 * one) ~at:0 ~until:10 () in
  steps v 4;
  check "without bit 5 no flag" (not (V.wave_irq v));
  check_int "but it stops" (wave_state v) stopped;
  (* loop: back to the start, the overshoot carried *)
  let v = playing ~control:(loop lor irq) ~f:(3 * one) ~at:0 ~until:10 () in
  set_start v (4 * sample);
  steps v 4;
  check_int "loop: start + 2" (pos v) (6 * sample);
  check "loop: flagged" (V.wave_irq v);
  check_int "loop: still running" (wave_state v land stopped) 0;
  V.clear_irqs v;
  check "loop: next end in 2" (V.frames_to_irq v = Some 2);
  steps v 2;
  check_int "loop again: start + 2" (pos v) (6 * sample);
  (* both ways: turn round at the end, then at the start *)
  let v = playing ~control:(loop lor both_ways) ~f:(3 * one) ~at:0 ~until:10 () in
  set_start v (4 * sample);
  steps v 4;
  check_int "turned at the end: end - 2" (pos v) (8 * sample);
  check_int "now going down" (wave_state v land down) down;
  V.step v;
  check_int "down: 5" (pos v) (5 * sample);
  V.step v;
  check_int "turned at the start: start + 2" (pos v) (6 * sample);
  check_int "going up" (wave_state v land down) 0;
  (* down to the start and stop there *)
  let v = playing ~control:(down lor irq) ~f:(3 * one) ~at:10 ~until:20 () in
  set_start v (4 * sample);
  check "down: 2 frames to the start" (V.frames_to_irq v = Some 2);
  steps v 2;
  check_int "down: at the start" (pos v) (4 * sample);
  check "down: flagged" (V.wave_irq v);
  check_int "down: stopped" (wave_state v land stopped) stopped;
  (* down without loop past the start: stops at the start *)
  let v = playing ~control:down ~f:(4 * one) ~at:10 ~until:20 () in
  set_start v (4 * sample);
  steps v 2;
  check_int "down past the start: the start" (pos v) (4 * sample);
  (* rollover: flag at the end and run on *)
  let v = playing ~control:irq ~f:(3 * one) ~at:0 ~until:10 () in
  volume_control v (rollover lor stopped);
  steps v 4;
  check "rollover: flagged" (V.wave_irq v);
  check_int "rollover: runs on" (pos v) (12 * sample);
  check_int "rollover: not stopped" (wave_state v land stopped) 0;
  V.clear_irqs v;
  check "rollover past the end: flags next frame" (V.frames_to_irq v = Some 1);
  V.step v;
  check "rollover: flags again" (V.wave_irq v);
  check_int "rollover: 15" (pos v) (15 * sample);
  (* a loop takes precedence over rollover (the SDK) *)
  let v = playing ~control:(loop lor irq) ~f:(3 * one) ~at:0 ~until:10 () in
  set_start v (4 * sample);
  volume_control v (rollover lor stopped);
  steps v 4;
  check_int "loop over rollover: start + 2" (pos v) (6 * sample);
  check "and flagged" (V.wave_irq v);
  (* the counter wraps at 20 bits of address *)
  let v = playing ~control:0 ~f:(16 * one) ~at:0 ~until:0 () in
  set_end v ((1 lsl 29) - 1);
  set_at v ((1 lsl 29) - (8 * sample));
  volume_control v (rollover lor stopped);
  let jumped = V.copy v in
  V.step v;
  check_int "rolling on wraps at 1MB" (pos v) (8 * sample);
  V.run jumped 1;
  check_int "and in a jump" (pos jumped) (8 * sample);
  V.run jumped 2;
  check_int "and on past it" (pos jumped) (40 * sample)

let test_ramp () =
  let ramp ?(control = irq) ~rate ~from ~start ~until () =
    let v = V.create () in
    byte_reg v V.Ramp_start start;
    byte_reg v V.Ramp_end until;
    byte_reg v V.Ramp_rate rate;
    set_volume v from;
    volume_control v control;
    v
  in
  let v = ramp ~rate:0x3F ~from:0x100 ~start:0x10 ~until:0x20 () in
  V.step v;
  check_int "63 steps a frame" (volume v) (0x100 + 63);
  check "the end in 5 frames" (V.frames_to_irq v = Some 4);
  steps v 3;
  check "not yet" (not (V.volume_irq v));
  V.step v;
  check "the ramp's flag" (V.volume_irq v);
  check_int "stopped at the end" (volume v) 0x200;
  check_int "with bit 0" (volume_state v land stopped) stopped;
  let after rate n = let v = ramp ~control:0 ~rate ~from:0x100 ~start:0 ~until:0xFF () in steps v n; volume v in
  check_int "41h: one step in 8 frames, not before" (after 0x41 7) 0x100;
  check_int "41h: one step in 8 frames" (after 0x41 8) 0x101;
  check_int "81h: one in 64" (after 0x81 64) 0x101;
  check_int "81h: not at 63" (after 0x81 63) 0x100;
  check_int "C1h: one in 512" (after 0xC1 512) 0x101;
  check_int "C1h: not at 511" (after 0xC1 511) 0x100;
  check_int "7Fh: 63 in 8" (after 0x7F 8) (0x100 + 63);
  let v = ramp ~control:(down lor irq) ~rate:0x20 ~from:0x200 ~start:0x10 ~until:0x30 () in
  steps v 8;
  check_int "down 32 a frame to the start" (volume v) 0x100;
  check "down: flagged" (V.volume_irq v);
  check_int "down: stopped" (volume_state v land stopped) stopped;
  let v = ramp ~control:(loop lor both_ways) ~rate:0x30 ~from:0x1F0 ~start:0x10 ~until:0x20 () in
  V.step v;
  check_int "tremolo: turned at the end" (volume v) (0x200 - 0x20);
  check_int "tremolo: going down" (volume_state v land down) down

let test_levels () =
  let dram = Bytes.make 0x100000 '\000' in
  Bytes.set_int8 dram 0 0x40;
  Bytes.set_int8 dram 1 0x40;
  let level ?(pan = 0) vol = let v = playing ~vol ~pan ~at:0 ~until:10 () in V.output v ~dram in
  check "full volume, full left" (level full = (0x4000, 0));
  check "volume 0 is silent" (level 0 = (0, 0));
  Bytes.set_int8 dram 0 (-0x40);
  check "volume 0 is silent below zero too" (level 0 = (0, 0));
  Bytes.set_int8 dram 0 0x40;
  let l, _ = level (full - 256) in
  (* 1.002709201^-256 = 0.50025: 6.02 dB *)
  check_int "256 steps down: 6.02 dB" l 8196;
  let l, _ = level (full - 1) in
  check_int "one step down: 0.0235 dB" l 16339;
  check "full right" (level ~pan:15 full = (0, 0x4000));
  check "the middle" (level ~pan:7 full = (11585, 11585));
  for pan = 0 to 15 do
    let l, r = level ~pan full in
    let power = (l * l) + (r * r) in
    check (Printf.sprintf "pan %d keeps the power" pan) (abs (power - (0x4000 * 0x4000)) < 0x4000 * 0x4000 / 1000)
  done;
  let l1, r1 = level ~pan:3 full and l2, r2 = level ~pan:11 full in
  check "pans 3 and 11 lean each way" (l1 > r1 && r2 > l2)

let test_samples () =
  let dram = Bytes.make 0x100000 '\000' in
  Bytes.set_int8 dram 0 0;
  Bytes.set_int8 dram 1 0x40;
  Bytes.set_int8 dram 2 (-0x40);
  let at p = let v = playing ~at:0 ~until:10 () in set_at v p; fst (V.output v ~dram) in
  check_int "on sample 1" (at sample) 0x4000;
  check_int "halfway 0 to 40h" (at (sample / 2)) 0x2000;
  check_int "a quarter" (at (sample / 4)) 0x1000;
  check_int "halfway 40h to -40h" (at (sample + (sample / 2))) 0;
  check_int "a signed byte" (at (2 * sample)) (-0x4000);
  (* 16-bit: the word at bits 16-0 in the 256KB bank of bits 19-18 *)
  Bytes.set_int16_le dram 0x40006 0x1234;
  Bytes.set_int16_le dram 0x40008 (-0x1000);
  let at16 a = let v = playing ~control:data16 ~at:0 ~until:10 () in set_at v (a * sample); fst (V.output v ~dram) in
  check_int "16-bit at 40003h: byte 40006h" (at16 0x40003) 0x1234;
  check_int "bit 17 is not used" (at16 0x60003) 0x1234;
  check_int "the next word" (at16 0x40004) (-0x1000);
  let v = playing ~control:data16 ~at:0 ~until:10 () in
  set_at v ((0x40003 * sample) + (sample / 2));
  check_int "16-bit halfway" (fst (V.output v ~dram)) ((0x1234 - 0x1000) / 2);
  let v = playing ~control:stopped ~at:1 ~until:10 () in
  check_int "a stopped voice still sounds its sample" (fst (V.output v ~dram)) 0x4000

(* random voices: [run] against stepping, and [frames_to_irq] against the
   flags *)
let random_voice st =
  let v = V.create () in
  let int n = Random.State.int st n in
  let span = 1 + int 64 in
  let near () = (int (span * sample)) + if int 8 = 0 then (1 lsl 29) - (span * sample) else 0 in
  set_start v (near ());
  set_end v (near ());
  set_at v (near ());
  V.write v V.Frequency (if int 6 = 0 then 0 else int 0x10000);
  byte_reg v V.Ramp_start (int 256);
  byte_reg v V.Ramp_end (int 256);
  byte_reg v V.Ramp_rate (int 256);
  set_volume v (int 4096);
  let control () = int 0x100 land lnot (if int 4 = 0 then 0 else stopped lor stop) in
  wave_control v (control ());
  volume_control v (control ());
  v

let bytes_of v =
  let w = C.writer () in
  V.write_state w v;
  C.contents w

let test_run () =
  let st = Random.State.make [| 6; 2 |] in
  for trial = 1 to 3000 do
    let v = random_voice st in
    let n = Random.State.int st 3000 in
    let jumped = V.copy v and walked = V.copy v in
    V.run jumped n;
    steps walked n;
    if bytes_of jumped <> bytes_of walked then
      check (Printf.sprintf "trial %d: %d frames in jumps and in steps" trial n) false;
    let flags v = (V.wave_irq v, V.volume_irq v) in
    let before = flags v in
    match V.frames_to_irq v with
    | None ->
      let w = V.copy v in
      V.run w 5000;
      if flags w <> before then check (Printf.sprintf "trial %d: no flag was due" trial) false
    | Some f ->
      let w = V.copy v in
      V.run w (f - 1);
      if flags w <> before then check (Printf.sprintf "trial %d: a flag before frame %d" trial f) false;
      V.step w;
      if flags w = before then check (Printf.sprintf "trial %d: no flag at frame %d" trial f) false
  done

(* Every guest-writable corner: limits equal or crossed, increments 0 and
   the largest, positions at 0 and the top, every way to meet a limit,
   rollover, ramps from start to start. [run] takes at most one step a
   frame (each pass of its loop moves at least one frame), so a hundred
   thousand frames finish; and it still equals stepping. *)
let test_edges () =
  let top = (1 lsl 29) - 1 in
  let positions = [ 0; 100 * sample; top ] in
  let frequencies = [ 0; 0x0002; one; 0xFFFE ] in
  let controls =
    [ 0; loop; loop lor both_ways; loop lor both_ways lor down; down; irq; irq lor loop lor both_ways;
      down lor loop ]
  in
  let ramps = [ (0, 0, 0); (0x80, 0x80, 0x80); (0xFF, 0, 0xFF); (0, 0xFF, 0) ] in
  let rates = [ 0; 0x3F; 0xC1; 0xFF ] in
  let volume_controls = [ 0; loop; loop lor both_ways; down lor loop lor both_ways; irq; rollover ] in
  let case = ref 0 in
  List.iter (fun start -> List.iter (fun finish -> List.iter (fun at -> List.iter (fun f ->
    List.iter (fun control ->
      incr case;
      let v = V.create () in
      set_start v start;
      set_end v finish;
      set_at v at;
      V.write v V.Frequency f;
      let rs, re, vol = List.nth ramps (!case mod List.length ramps) in
      byte_reg v V.Ramp_start rs;
      byte_reg v V.Ramp_end re;
      set_volume v (vol lsl 4);
      byte_reg v V.Ramp_rate (List.nth rates (!case / 3 mod List.length rates));
      volume_control v (List.nth volume_controls (!case mod List.length volume_controls));
      wave_control v control;
      let jumped = V.copy v and walked = V.copy v in
      V.run jumped 2_000;
      steps walked 2_000;
      if bytes_of jumped <> bytes_of walked then
        check (Printf.sprintf "corner %d: jumps and steps" !case) false;
      V.run v 100_000)
      controls) frequencies) positions) positions) positions;
  check "every corner ran a hundred thousand frames" (!case = 3 * 3 * 3 * 4 * 8)

let test_state () =
  let st = Random.State.make [| 9 |] in
  let v = random_voice st in
  V.run v 77;
  let s = bytes_of v in
  check_int "48 bytes" (String.length s) 48;
  let r = C.reader s in
  let back = V.read_state r in
  C.end_of_input r;
  check "round trip" (bytes_of back = s);
  let w1 = V.copy v and w2 = back in
  V.run w1 500;
  V.run w2 500;
  check "the copy from the record runs the same" (bytes_of w1 = bytes_of w2);
  let set_u8 i x = let b = Bytes.of_string s in Bytes.set_uint8 b i x; Bytes.to_string b in
  let set_int i x = let b = Bytes.of_string s in Bytes.set_int64_be b i (Int64.of_int x); Bytes.to_string b in
  let invalid s = match V.read_state (C.reader s) with _ -> false | exception C.Invalid _ -> true in
  check "a control bit 7 is refused" (invalid (set_u8 0 0x80));
  check "a wave position past 29 bits" (invalid (set_int 2 (1 lsl 29)));
  check "an end past 29 bits" (invalid (set_int 18 (1 lsl 29)));
  check "a frequency past 16 bits" (invalid (set_int 26 0x10000));
  check "a volume position past 21 bits" (invalid (set_int 36 (1 lsl 21)));
  check "pan 16" (invalid (set_u8 47 16));
  check "the top values are read" (not (invalid (set_int 36 ((1 lsl 21) - 1))))

let () =
  test_registers ();
  test_spacing ();
  test_limits ();
  test_ramp ();
  test_levels ();
  test_samples ();
  test_run ();
  test_edges ();
  test_state ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n" !failed;
    exit 1
  end;
  print_endline "dos gus voice: all passed"
