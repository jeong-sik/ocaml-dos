(* SHA-1 and the ROM: telling ROMs apart, the checks that stop a wrong
   map, and what the decoded ROM holds. *)

open Mt32_fixture
module R = Midi_mt32_rom
module B = Mt32_rom_builder

let test_sha1 () =
  List.iter
    (fun (name, input, want) -> checks ("sha1 " ^ name) (Midi_sha1.digest input) want)
    [
      (* NIST's SHA-1 examples (FIPS 180-2 appendix A) *)
      ("abc", "abc", "a9993e364706816aba3e25717850c26c9cd0d89d");
      ("448 bits", "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq", "84983e441c3bd26ebaae4aa1f95129e5e54670f1");
      ("a million a", String.make 1_000_000 'a', "34aa973cd4c4daa4f61eeb2bdbad27316534016f");
      ("empty", "", "da39a3ee5e6b4b0d3255bfef95601890afd80709");
      (* the padding at the block edges; values from Python's hashlib *)
      ("55 x", String.make 55 'x', "cef734ba81a024479e09eb5a75b6ddae62e6abf1");
      ("56 x", String.make 56 'x', "901305367c259952f4e7af8323f480d59f81335b");
      ("63 x", String.make 63 'x', "0ddc4e0cccd9a12850deb5abb0853a4425559fec");
      ("64 x", String.make 64 'x', "bb2fa3ee7afb9f54c6dfb5d021f14b1ffe40c163");
      ("119 x", String.make 119 'x', "4300320394f7ee239bcdce7d3b8bcee173a0cd5c");
      ("120 x", String.make 120 'x', "ceb2821639c4b6dcb10bce0e522ca2e608ce056d");
    ]

let control = Lazy.force B.the_control
let pcm = Lazy.force B.the_pcm
let known = Lazy.force B.the_known

let expect_error name result want =
  match result with
  | Ok _ -> check (name ^ ": loaded") false
  | Error e -> check (Printf.sprintf "%s: %s" name (R.error_message e)) (e = want)

let edited edit = B.control ~edit ()

(* a control ROM changed by [edit], with a known table that knows it *)
let load_edited ?map edit =
  let control = edited edit in
  R.load ~known:(B.known_of ?map ~control ~pcm ()) ~control ~pcm

let test_known () =
  check "loads" (Result.is_ok (R.load ~known ~control ~pcm));
  expect_error "unknown control"
    (R.load ~known:{ known with controls = [] } ~control ~pcm)
    (Unknown { rom = Control; sha1 = Midi_sha1.digest control });
  expect_error "unknown PCM"
    (R.load ~known:{ known with pcms = [] } ~control ~pcm)
    (Unknown { rom = Pcm; sha1 = Midi_sha1.digest pcm });
  (* the real table does not know the test's bytes: no way round it *)
  expect_error "real table" (R.load ~known:Midi_mt32_known.roms ~control ~pcm)
    (Unknown { rom = Control; sha1 = Midi_sha1.digest control });
  expect_error "models differ"
    (R.load ~known:(B.known_of ~pcm_model:Cm32l ~control ~pcm ()) ~control ~pcm)
    (Models_differ { control = Mt32; pcm = Cm32l });
  let short = String.sub control 0 0x8000 in
  expect_error "short control"
    (R.load ~known:(B.known_of ~control:short ~pcm ()) ~control:short ~pcm)
    (Size { rom = Control; length = 0x8000; expected = R.control_window });
  (* 256 waves want the 1 MB PCM ROM *)
  expect_error "PCM size"
    (R.load ~known:(B.known_of ~map:{ B.map with pcm_count = 256 } ~control ~pcm ()) ~control ~pcm)
    (Size { rom = Pcm; length = B.pcm_bytes; expected = 2 * B.pcm_bytes })

let test_map_checks () =
  let near_end = R.control_window - 4 in
  List.iter
    (fun (name, map, table) -> expect_error name (load_edited ~map ignore) (Table_outside table))
    [
      ("wave table", { B.map with pcm_table = near_end }, R.Wave_table);
      ("bank A map", { B.map with bank_a = { B.map.bank_a with at = near_end } }, Bank_a);
      ("rhythm map", { B.map with rhythm_bank = near_end }, Rhythm_bank);
      ("rhythm keys", { B.map with rhythm_keys = near_end }, Rhythm_keys);
      ("timbre maxima", { B.map with timbre_max = near_end }, Timbre_max);
      ("system maxima", { B.map with system_max = near_end }, System_max);
      ("table before the ROM", { B.map with reserve = -4 }, Reserve);
      ("no waves below 0", { B.map with pcm_count = -1 }, Wave_table);
      ("waves past min_int", { B.map with pcm_count = (max_int / 4) + 1 }, Wave_table);
      (* times 4 wraps to 4 *)
      ("waves that wrap", { B.map with pcm_count = (1 lsl 61) + 1 }, Wave_table);
    ];
  (* a table may end on the last byte *)
  let maxima_at at b = B.put b at B.timbre_max in
  let last = R.control_window - List.length B.timbre_max in
  check "table at the end loads" (Result.is_ok (load_edited ~map:{ B.map with timbre_max = last } (maxima_at last)));
  expect_error "table one past the end"
    (load_edited ~map:{ B.map with timbre_max = last + 1 } ignore)
    (Table_outside Timbre_max);
  (* offsets that a known table could hold, read nowhere *)
  List.iter
    (fun (name, map, bank) -> expect_error name (load_edited ~map ignore) (Timbre_outside { bank; index = 0 }))
    [
      ("bank A below the ROM", { B.map with bank_a = { B.map.bank_a with offset = -0x10000 } }, R.Bank_a);
      ("bank A offset overflows", { B.map with bank_a = { B.map.bank_a with offset = max_int } }, Bank_a);
      (* timbre 0 at max_int - 100: the end overflows *)
      ("bank A far offset", { B.map with bank_a = { B.map.bank_a with offset = max_int - B.a_at - 100 } }, Bank_a);
      ("bank B below the ROM", { B.map with bank_b = { B.map.bank_b with offset = -0x10000 } }, Bank_b);
      ( "bank B far offset",
        { B.map with bank_b = { B.map.bank_b with offset = max_int - (B.b_at - B.map.bank_b.offset) - 5 } },
        Bank_b );
    ];
  (* wave 3 at 0x20000 words, 0x40000 long: past the 256 K words *)
  expect_error "wave outside" (load_edited (fun b -> B.put b (B.map.pcm_table + 12) [ 0x40; 0x70 ])) (Wave_outside 3);
  (* the last word that fits, as wave 2 already is, loads; one unit
     longer does not *)
  check "wave at the end loads" (Result.is_ok (load_edited ignore));
  expect_error "wave one unit past the end" (load_edited (fun b -> B.put b (B.map.pcm_table + 9) [ 0x10 ])) (Wave_outside 2);
  expect_error "bank A timbre outside"
    (load_edited (fun b -> B.put_word b (B.map.bank_a.at + 10) (R.control_window - R.timbre_size + 1)))
    (Timbre_outside { bank = Bank_a; index = 5 });
  check "bank A timbre at the end loads"
    (Result.is_ok (load_edited (fun b -> B.put_word b (B.map.bank_a.at + 10) (R.control_window - R.timbre_size))));
  (* a compressed timbre whose stored partials run past the end *)
  expect_error "bank B timbre outside"
    (load_edited (fun b ->
         let at = R.control_window - 100 in
         B.put_word b (B.map.bank_b.at + 6) (at - B.map.bank_b.offset);
         B.put b at (B.common ~timbre:0 ~mute:15)))
    (Timbre_outside { bank = Bank_b; index = 3 });
  (* the last stored partial of a compressed timbre may end on the last byte *)
  let compressed_at at b =
    B.put_word b (B.map.bank_b.at + 6) (at - B.map.bank_b.offset);
    B.put b at (B.common ~timbre:0 ~mute:15)
  in
  let full = 14 + (4 * 58) in
  check "bank B timbre at the end loads" (Result.is_ok (load_edited (compressed_at (R.control_window - full))));
  expect_error "bank B timbre one past the end"
    (load_edited (compressed_at (R.control_window - full + 1)))
    (Timbre_outside { bank = Bank_b; index = 3 });
  expect_error "program above 127" (load_edited (fun b -> B.put b (B.map.programs + 2) [ 128 ]))
    (Program_outside { part = 2; program = 128 });
  expect_error "patch maximum" (load_edited (fun b -> B.put b B.map.patch_max [ 4 ])) (Patch_maximum { cell = 0; value = 4 });
  expect_error "patch maximum number" (load_edited (fun b -> B.put b (B.map.patch_max + 1) [ 64 ]))
    (Patch_maximum { cell = 1; value = 64 })

(* The word's bits from 15 down, as midi_mt32_rom.mli states them;
   [s] is the first byte, [c] the second. *)
type source = S of int | C of int

let layout = [ S 7; C 6; S 6; S 5; S 4; S 3; S 2; S 1; S 0; C 5; C 4; C 3; C 2; C 1; C 0; C 7 ]

let unshuffled s c =
  List.fold_left (fun w b -> (w lsl 1) lor match b with S n -> (s lsr n) land 1 | C n -> (c lsr n) land 1) 0 layout

(* The fact the layout restates: Munt (Synth.cpp:660) lists the source
   bit of output bits 15..0, counting from bit 7 of [s] as 0 to bit 0
   of [c] as 15. *)
let test_layout () =
  checkl "layout is Munt's order"
    (List.map (function S n -> 7 - n | C n -> 15 - n) layout)
    [ 0; 9; 1; 2; 3; 4; 5; 6; 7; 10; 11; 12; 13; 14; 15; 8 ]

(* every word of the ROM, the last included *)
let words_wrong t =
  let wrong = ref 0 in
  for i = 0 to R.pcm_words t - 1 do
    let s, c = B.pcm_pair i in
    if R.pcm_word t i <> unshuffled s c then incr wrong
  done;
  !wrong

let test_pcm t =
  checki "PCM words" (R.pcm_words t) (B.pcm_bytes / 2);
  let wrong = ref 0 in
  for i = 0 to 0xFFFF do
    if R.pcm_word t i <> unshuffled (i lsr 8) (i land 0xFF) then incr wrong
  done;
  checki "every byte pair's word" !wrong 0;
  checki "every word" (words_wrong t) 0;
  (* single bits, written out: s7 c6 s6..s0 c5..c0 c7 *)
  checki "s bit 7 -> 15" (R.pcm_word t 0x8000) 0x8000;
  checki "c bit 7 -> 0" (R.pcm_word t 0x0080) 0x0001;
  checki "c bit 6 -> 14" (R.pcm_word t 0x0040) 0x4000;
  checki "s bit 0 -> 7" (R.pcm_word t 0x0100) 0x0080;
  checki "c bit 0 -> 1" (R.pcm_word t 0x0001) 0x0002;
  checki "waves" (R.waves t) 4;
  let w i (address, length, looped, pitch) =
    let v = R.wave t i in
    let n = Printf.sprintf "wave %d " i in
    checki (n ^ "address") v.address address;
    checki (n ^ "length") v.length length;
    check (n ^ "loop") (v.looped = looped);
    checki (n ^ "pitch") v.pitch pitch
  in
  w 0 (0, 0x800, false, 0x1234);
  w 1 (0x800, 0x4000, true, 0xABCD);
  w 2 (0x3F800, 0x800, false, 0x0001);
  w 3 (0x8000, 0x20000, false, 0x0F00)

let padded_max = Array.of_list (B.common_max @ List.concat (List.init 4 (fun _ -> B.partial_max)))
let clamp l = List.mapi (fun i v -> min v padded_max.(i)) l
let timbre t i = List.init R.timbre_size (fun j -> Char.code (R.timbres t).[(i * R.padded_timbre) + j])
let padding t i = String.sub (R.timbres t) ((i * R.padded_timbre) + R.timbre_size) (R.padded_timbre - R.timbre_size)

(* A compressed timbre, rebuilt by walking the partials: partial 0 and
   each partial whose mute bit is set take the next stored partial; the
   others repeat the partial before. The device reads the mute byte
   lowered to its maximum. *)
let decompressed ~timbre ~mute =
  let bits = min mute B.mute_max in
  let rec walk p next last =
    if p = 4 then []
    else if p = 0 || (bits lsr p) land 1 = 1 then
      let partial = B.partial ~timbre ~stored:next in
      partial :: walk (p + 1) (next + 1) partial
    else last :: walk (p + 1) next last
  in
  B.common ~timbre ~mute @ List.concat (walk 0 0 [])

let test_timbres t =
  let bad = ref [] in
  let expect name i want = if timbre t i <> clamp want then bad := (name, i) :: !bad in
  for i = 0 to 63 do
    expect "bank A" i (B.uncompressed ~timbre:i);
    expect "bank B" (64 + i) (decompressed ~timbre:(64 + i) ~mute:(B.b_mute i))
  done;
  for i = 0 to B.rhythm_count_of B.map - 1 do
    expect "rhythm" (192 + i) (decompressed ~timbre:(192 + i) ~mute:(B.rhythm_mute i));
    expect "rhythm repeat" (222 + i) (decompressed ~timbre:(192 + i) ~mute:(B.rhythm_mute i))
  done;
  List.iter (fun (n, i) -> check (Printf.sprintf "%s timbre %d" n i) false) (List.rev !bad);
  let zero = List.init R.timbre_size (fun _ -> 0) in
  for i = 128 to 191 do
    if timbre t i <> zero then check (Printf.sprintf "bank M %d zero" i) false
  done;
  for i = 252 to 255 do
    if timbre t i <> zero then check (Printf.sprintf "rhythm %d zero" i) false
  done;
  for i = 0 to 255 do
    if padding t i <> String.make 10 '\000' then check (Printf.sprintf "padding %d" i) false
  done;
  (* the source has values above the maxima, so clamping happened *)
  check "some cell clamped" (timbre t 0 <> B.uncompressed ~timbre:0);
  checki "a compressed timbre's mute byte" (List.nth (timbre t 75) 12) (B.b_mute 11);
  (* mute byte 50h is read as 15: all four partials stored *)
  checki "mute above its maximum" (List.nth (timbre t 127) 12) 15;
  check "mute above its maximum: partial 3 its own"
    (List.filteri (fun j _ -> j >= 14 + (3 * 58)) (timbre t 127)
    <> List.filteri (fun j _ -> j >= 14 && j < 14 + 58) (timbre t 127))

(* A CM-32L's shape: 256 waves, a 1 MB PCM ROM, 64 rhythm timbres and
   no repeat. *)
let test_wide () =
  let t = B.wide_rom () in
  check "wide model" (R.model t = Cm32l);
  checki "wide PCM words" (R.pcm_words t) (B.wide_pcm_bytes / 2);
  checki "wide waves" (R.waves t) 256;
  checki "wide every word" (words_wrong t) 0;
  let last = R.wave t 255 in
  checkl "last wave" [ last.address; last.length; Bool.to_int last.looped; last.pitch ] [ 0x7F800; 0x800; 1; 765 ];
  let bad = ref 0 in
  for i = 0 to 63 do
    if timbre t (192 + i) <> clamp (decompressed ~timbre:(192 + i) ~mute:(B.rhythm_mute i)) then incr bad
  done;
  checki "wide rhythm timbres" !bad 0;
  check "wide rhythm 60 not silent" (timbre t 252 <> List.init R.timbre_size (fun _ -> 0))

let test_tables t =
  let bytes s = List.init (String.length s) (fun i -> Char.code s.[i]) in
  let p = R.profile t in
  checkl "reserve" (bytes p.reserve) B.reserve;
  checkl "pan" (bytes p.pan) B.pan;
  checkl "programs" (bytes p.programs) B.programs;
  checkl "rhythm maxima" (bytes p.rhythm_max) B.rhythm_max;
  checkl "patch maxima" (bytes p.patch_max) B.patch_max;
  checkl "system maxima" (bytes p.system_max) B.system_max;
  checkl "timbre maxima"
    (List.init R.padded_timbre (Midi_mt32_profile.timbre_cell_max p))
    (Array.to_list padded_max @ List.init 10 (fun _ -> 0));
  checkl "rhythm setup" (bytes p.rhythm_setup) (List.init (85 * 4) (fun n -> B.key_byte ~key:(n / 4) ~cell:(n mod 4)));
  checks "name" (R.name t) "test ROM";
  check "model" (R.model t = Mt32)

(* The real table, checked for what can be checked without the ROMs:
   distinct digests, each map inside 64 KB, each model with a PCM ROM. *)
let test_real_table () =
  let k = Midi_mt32_known.roms in
  checki "real controls" (List.length k.controls) 12;
  checki "real PCMs" (List.length k.pcms) 2;
  let digests = List.map fst k.controls @ List.map fst k.pcms in
  checki "distinct digests" (List.length (List.sort_uniq compare digests)) 14;
  List.iter
    (fun (sha1, (c : R.control)) ->
      check (c.name ^ " digest is 40 hex digits") (String.length sha1 = 40);
      let m = c.map in
      let inside at size = at >= 0 && at + size <= R.control_window in
      check (c.name ^ " tables inside")
        (List.for_all
           (fun (at, size) -> inside at size)
           [
             (m.pcm_table, 4 * m.pcm_count);
             (m.bank_a.at, 128);
             (m.bank_b.at, 128);
             (m.rhythm_bank, 128);
             (m.rhythm_keys, 340);
             (m.reserve, 9);
             (m.pan, 9);
             (m.programs, 8);
             (m.rhythm_max, 4);
             (m.patch_max, 16);
             (m.system_max, 23);
             (m.timbre_max, 72);
           ]);
      check (c.name ^ " PCM ROM") (List.exists (fun (_, model) -> model = c.model) k.pcms);
      check (c.name ^ " waves") ((m.pcm_count = 256) = (c.model = Cm32l)))
    k.controls

let run () =
  test_sha1 ();
  test_known ();
  test_map_checks ();
  test_layout ();
  test_wide ();
  let t = B.rom () in
  test_pcm t;
  test_timbres t;
  test_tables t;
  test_real_table ()
