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
    ];
  (* wave 3 at 0x20000 words, 0x40000 long: past the 256 K words *)
  expect_error "wave outside" (load_edited (fun b -> B.put b (B.map.pcm_table + 12) [ 0x40; 0x70 ])) (Wave_outside 3);
  (* the last word that fits, as wave 2 already is, loads *)
  check "wave at the end loads" (Result.is_ok (load_edited ignore));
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
  expect_error "program above 127" (load_edited (fun b -> B.put b (B.map.programs + 2) [ 200 ]))
    (Program_outside { part = 2; program = 200 });
  expect_error "patch maximum" (load_edited (fun b -> B.put b B.map.patch_max [ 4 ])) (Patch_maximum { cell = 0; value = 4 });
  expect_error "patch maximum number" (load_edited (fun b -> B.put b (B.map.patch_max + 1) [ 64 ]))
    (Patch_maximum { cell = 1; value = 64 })

(* Synth.cpp:654-670 as Munt states it: output bit 15 - u is input bit
   order.(u), counted from bit 7 of the first byte. *)
let order = [| 0; 9; 1; 2; 3; 4; 5; 6; 7; 10; 11; 12; 13; 14; 15; 8 |]

let unshuffled s c =
  let bit n = if n < 8 then (s lsr (7 - n)) land 1 else (c lsr (15 - n)) land 1 in
  Array.fold_left ( lor ) 0 (Array.mapi (fun u n -> bit n lsl (15 - u)) order)

let test_pcm t =
  checki "PCM words" (R.pcm_words t) (B.pcm_bytes / 2);
  let wrong = ref 0 in
  for i = 0 to 0xFFFF do
    if R.pcm_word t i <> unshuffled (i lsr 8) (i land 0xFF) then incr wrong
  done;
  checki "every byte pair's word" !wrong 0;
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

(* A compressed timbre, rebuilt another way: partial p is the stored
   partial counted by the mute bits 1..p. *)
let decompressed ~timbre ~mute =
  B.common ~timbre ~mute
  @ List.concat
      (List.init 4 (fun p ->
           let k = B.popcount (mute land ((1 lsl (p + 1)) - 2)) in
           B.partial ~timbre ~stored:k))

let test_timbres t =
  let bad = ref [] in
  let expect name i want = if timbre t i <> clamp want then bad := (name, i) :: !bad in
  for i = 0 to 63 do
    expect "bank A" i (B.uncompressed ~timbre:i);
    expect "bank B" (64 + i) (decompressed ~timbre:(64 + i) ~mute:(B.b_mute i))
  done;
  for i = 0 to B.rhythm_count - 1 do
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
  checki "a compressed timbre's mute byte" (List.nth (timbre t 75) 12) (B.b_mute 11)

let test_tables t =
  let bytes s = List.init (String.length s) (fun i -> Char.code s.[i]) in
  checkl "reserve" (bytes (R.reserve t)) B.reserve;
  checkl "pan" (bytes (R.pan t)) B.pan;
  checkl "programs" (bytes (R.programs t)) B.programs;
  checkl "rhythm maxima" (bytes (R.rhythm_max t)) B.rhythm_max;
  checkl "patch maxima" (bytes (R.patch_max t)) B.patch_max;
  checkl "system maxima" (bytes (R.system_max t)) B.system_max;
  checkl "timbre maxima" (bytes (R.timbre_max t)) (Array.to_list padded_max @ List.init 10 (fun _ -> 0));
  checkl "rhythm setup" (bytes (R.rhythm_setup t)) (List.init (85 * 4) (fun n -> B.key_byte ~key:(n / 4) ~cell:(n mod 4)));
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
  let t = B.rom () in
  test_pcm t;
  test_timbres t;
  test_tables t;
  test_real_table ()
