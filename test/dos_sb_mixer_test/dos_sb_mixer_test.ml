(* RFC 0008 stage 3b2: the SB16's CT1745 mixer on its own. What every
   index reads after a reset; the 5-bit levels and the registers kept as
   written; the CT1345's registers over the new ones; the stereo switch;
   the gains on the DACs and the FM chip; that a write lets a listener
   turn the time before it into sound first; and the snapshot record. *)

module M = Dos_sb_mixer
module C = Dos_snap_codec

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

let set m i v =
  M.set_index m i;
  M.write m ~before:ignore v

let get m i =
  M.set_index m i;
  M.read m

let reads m = List.init 256 (get m)

(* What every index reads after a reset: the Guide's Figure 4-3 with
   master, voice, MIDI and CD at level 31 (RFC 0008, decision 10). *)
let reset_read i =
  if i = 0x00 then 0x00
  else if List.mem i [ 0x04; 0x22; 0x26; 0x28 ] then 0xFF
  else if i = 0x2E || i = 0x0A then 0x00
  else if i = 0x0E then 0x11
  else if i >= 0x30 && i <= 0x37 then 0xF8
  else if i >= 0x38 && i <= 0x3B then 0x00
  else if i = 0x3C then 0x1F
  else if i = 0x3D then 0x15
  else if i = 0x3E then 0x0B
  else if i >= 0x3F && i <= 0x43 then 0x00
  else if i >= 0x44 && i <= 0x47 then 0x80
  else 0x0A

let registers =
  [ 0x04; 0x0A; 0x0E; 0x22; 0x26; 0x28; 0x2E ] @ List.init (0x47 - 0x30 + 1) (fun k -> 0x30 + k)

let test_reset () =
  let m = M.create M.Ct1745 in
  check_int "the index at power-on" (M.index m) 0x00;
  for i = 0 to 255 do
    check_int (Printf.sprintf "%02Xh at power-on" i) (get m i) (reset_read i)
  done;
  for i = 1 to 255 do
    set m i 0x5A
  done;
  for i = 0 to 255 do
    if not (List.mem i registers) then
      check_int (Printf.sprintf "%02Xh drops a write" i) (get m i) (reset_read i)
  done;
  check_int "the writes reached the registers" (get m 0x3C) 0x5A;
  set m 0x00 0x37;
  for i = 0 to 255 do
    check_int (Printf.sprintf "%02Xh after 00h" i) (get m i) (reset_read i)
  done

let levels = List.init (0x3A - 0x30 + 1) (fun k -> 0x30 + k)
let as_written = List.init (0x47 - 0x3B + 1) (fun k -> 0x3B + k)

let test_levels () =
  let m = M.create M.Ct1745 in
  List.iter
    (fun i ->
      set m i 0xFF;
      check_int (Printf.sprintf "%02Xh keeps bits 7-3" i) (get m i) 0xF8;
      set m i 0x07;
      check_int (Printf.sprintf "%02Xh drops bits 2-0" i) (get m i) 0x00;
      set m i 0xA5;
      check_int (Printf.sprintf "%02Xh: A5h reads A0h" i) (get m i) 0xA0)
    levels;
  List.iter
    (fun i ->
      set m i 0xA5;
      check_int (Printf.sprintf "%02Xh reads A5h back" i) (get m i) 0xA5;
      set m i 0x5A;
      check_int (Printf.sprintf "%02Xh reads 5Ah back" i) (get m i) 0x5A)
    as_written

(* Each CT1345 volume and the two levels it stands for. *)
let compat = [ (0x04, 0x32, 0x33); (0x22, 0x30, 0x31); (0x26, 0x34, 0x35); (0x28, 0x36, 0x37); (0x2E, 0x38, 0x39) ]

let level_byte n = n lsl 3

let test_compat () =
  List.iter
    (fun (c, l, r) ->
      let m = M.create M.Ct1745 in
      let others = List.filter (fun i -> i <> c && i <> l && i <> r) registers in
      let before = List.map (get m) others in
      set m c 0x3C;
      check_int (Printf.sprintf "%02Xh 3Ch: left level 7" c) (get m l) (level_byte 7);
      check_int (Printf.sprintf "%02Xh 3Ch: right level 25" c) (get m r) (level_byte 25);
      check_int (Printf.sprintf "%02Xh reads its nibbles" c) (get m c) 0x3C;
      check (Printf.sprintf "%02Xh leaves the other registers" c) (List.map (get m) others = before);
      set m l (level_byte 2);
      set m r (level_byte 31);
      check_int (Printf.sprintf "%02Xh reads half of each level" c) (get m c) 0x1F;
      set m l (level_byte 30);
      set m r (level_byte 1);
      check_int (Printf.sprintf "%02Xh: levels 30 and 1" c) (get m c) 0xF0)
    compat;
  let m = M.create M.Ct1745 in
  set m 0x0A 0xFD;
  check_int "0Ah 5: the microphone at level 21" (get m 0x3A) (level_byte 21);
  check_int "0Ah reads 5" (get m 0x0A) 5;
  check_int "0Ah leaves the line" (get m 0x38) 0x00;
  set m 0x3A (level_byte 3);
  check_int "the microphone at 3: 0Ah reads 0" (get m 0x0A) 0;
  set m 0x3A (level_byte 31);
  check_int "the microphone at 31: 0Ah reads 7" (get m 0x0A) 7

let test_stereo () =
  let m = M.create M.Ct1745 in
  check "the switch is off at power-on" (not (M.stereo m));
  set m 0x0E 0x02;
  check "0Eh bit 1 turns it on" (M.stereo m);
  check_int "0Eh reads 13h" (get m 0x0E) 0x13;
  set m 0x0E 0xFD;
  check "0Eh with bit 1 clear turns it off" (not (M.stereo m));
  check_int "0Eh reads 11h" (get m 0x0E) 0x11;
  set m 0x0E 0x02;
  set m 0x00 0x00;
  check "00h turns it off" (not (M.stereo m))

(* Level n as -(31 - n) x 2 dB, out of 4096. *)
let db_gain n = Float.to_int (Float.round (4096. *. (10. ** (-.float_of_int ((31 - n) * 2) /. 20.))))
let full = 4096

let test_gains () =
  let unity = M.gain_unity in
  check_int "unity is full times full" unity (full * full);
  check_int "level 24 is -14dB" (db_gain 24) 817;
  check_int "level 0 is -62dB" (db_gain 0) 3;
  let m = M.create M.Ct1745 in
  check "reset: the DACs at unity" (M.dac_gains m = (unity, unity));
  check "reset: FM at unity" (M.fm_gains m = (unity, unity));
  for n = 0 to 31 do
    set m 0x32 (level_byte n);
    check (Printf.sprintf "voice %d left" n) (M.dac_gains m = (db_gain n * full, unity));
    check (Printf.sprintf "voice %d leaves FM" n) (M.fm_gains m = (unity, unity))
  done;
  set m 0x32 (level_byte 31);
  for n = 0 to 31 do
    set m 0x35 (level_byte n);
    check (Printf.sprintf "MIDI %d right" n) (M.fm_gains m = (unity, db_gain n * full));
    check (Printf.sprintf "MIDI %d leaves the DACs" n) (M.dac_gains m = (unity, unity))
  done;
  set m 0x35 (level_byte 31);
  set m 0x30 (level_byte 20);
  set m 0x31 (level_byte 9);
  check "master 20, 9: the DACs" (M.dac_gains m = (db_gain 20 * full, db_gain 9 * full));
  check "master 20, 9: FM" (M.fm_gains m = (db_gain 20 * full, db_gain 9 * full));
  set m 0x33 (level_byte 5);
  check "voice 5 right times master 9" (M.dac_gains m = (db_gain 20 * full, db_gain 5 * db_gain 9));
  let gains = (M.dac_gains m, M.fm_gains m) in
  set m 0x36 0x00;
  set m 0x37 0x00;
  List.iter (fun i -> set m i 0xF8) [ 0x38; 0x39; 0x3A ];
  List.iter (fun i -> set m i 0xFF) as_written;
  check "CD, line, microphone and 3Bh-47h leave the gains" ((M.dac_gains m, M.fm_gains m) = gains);
  set m 0x00 0x00;
  set m 0x22 0x0F;
  check "22h 0Fh: master levels 1 and 31" (M.dac_gains m = (db_gain 1 * full, unity));
  check "and on FM" (M.fm_gains m = (db_gain 1 * full, unity));
  set m 0x26 0xF0;
  check "26h F0h: MIDI levels 31 and 1" (M.fm_gains m = (db_gain 1 * full, db_gain 1 * full))

(* Every write to a register runs [before] once, while the mixer still
   reads and sounds as it did; a write to an index with no register runs
   none. *)
let test_before () =
  let state m i = (get m i, M.dac_gains m, M.fm_gains m, M.stereo m) in
  let try_write chip m (i, v) =
    let old = state m i in
    let seen = ref [] in
    M.set_index m i;
    M.write m ~before:(fun () -> seen := (M.read m, M.dac_gains m, M.fm_gains m, M.stereo m) :: !seen) v;
    let name = Printf.sprintf "%s %02Xh %02Xh" chip i v in
    if List.length !seen <> 1 then check (name ^ ": before runs once") false
    else check (name ^ ": before sees the mixer as it was") (List.hd !seen = old);
    check (name ^ ": the write changes something") (state m i <> old)
  in
  let none m (i, v) =
    let called = ref false in
    M.set_index m i;
    M.write m ~before:(fun () -> called := true) v;
    check (Printf.sprintf "%02Xh: no register, no before" i) (not !called)
  in
  let m = M.create M.Ct1745 in
  List.iter (try_write "CT1745" m)
    [ (0x32, 0x00); (0x34, 0x00); (0x30, 0x80); (0x04, 0xF0); (0x22, 0x0F); (0x26, 0x00); (0x28, 0x00);
      (0x2E, 0xFF); (0x0A, 0x07); (0x3A, 0x00); (0x0E, 0x02); (0x3C, 0x00); (0x47, 0x00); (0x00, 0x00) ];
  List.iter (none m) [ (0x0C, 0xFF); (0x48, 0xFF); (0x80, 0x01); (0x2F, 0xFF) ];
  let p = M.create M.Ct1345 in
  List.iter (try_write "CT1345" p) [ (0x04, 0x00); (0x26, 0x00); (0x0E, 0x02); (0x00, 0x00) ];
  List.iter (none p) [ (0x30, 0x00); (0x3C, 0x00) ]

let save m =
  let w = C.writer () in
  M.write_state w m;
  C.contents w

let load chip s =
  let m = M.create chip in
  let r = C.reader s in
  M.read_state r m;
  C.end_of_input r;
  m

let rejected s = match load M.Ct1745 s with _ -> false | exception C.Invalid _ -> true

let with_byte s k v =
  let b = Bytes.of_string s in
  Bytes.set b k (Char.chr v);
  Bytes.to_string b

let test_state () =
  let m = M.create M.Ct1745 in
  List.iter
    (fun (i, v) -> set m i v)
    [ (0x32, 0x48); (0x35, 0x10); (0x31, 0xA0); (0x3D, 0x7F); (0x47, 0x33); (0x0E, 0x02); (0x0A, 0x03) ];
  M.set_index m 0x44;
  let s = save m in
  check_int "a CT1745 record: the index, 24 registers and the switch" (String.length s) 26;
  let c = load M.Ct1745 s in
  check_int "the index" (M.index c) 0x44;
  check "every index reads the same" (reads c = reads m);
  check "the same switch" (M.stereo c = M.stereo m);
  check "the same gains" (M.dac_gains c = M.dac_gains m && M.fm_gains c = M.fm_gains m);
  M.set_index m 0x44;
  M.set_index c 0x44;
  check "saved again, the same bytes" (save c = s);
  check "a level with bit 0 set is refused" (rejected (with_byte s 1 0xF9));
  check "the microphone with bit 2 set is refused" (rejected (with_byte s (1 + 0x0A) 0x04));
  check "3Bh keeps every bit" (not (rejected (with_byte s (1 + 0x0B) 0xFF)));
  check "47h keeps every bit" (not (rejected (with_byte s (1 + 0x17) 0xFF)));
  check_int "a CT1345 record: the index and eight registers" (String.length (save (M.create M.Ct1345))) 9

let () =
  test_reset ();
  test_levels ();
  test_compat ();
  test_stereo ();
  test_gains ();
  test_before ();
  test_state ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_string "dos sb mixer: all passed\n"
