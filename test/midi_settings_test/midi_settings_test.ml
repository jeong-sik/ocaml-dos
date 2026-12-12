(* RFC 0009 「스냅숏」: what the MIDI bytes leave behind. Saved and read
   back, the settings save the same bytes and take the next bytes the
   same way; a copy is apart from its source. A sound module's own
   settings are the ones the bytes leave once it has played them, and a
   module started from read-back settings plays the next note as one
   that took every byte. A record past what the settings could hold is
   refused. *)

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

module C = Dos_snap_codec
module M = Midi_settings
module B = Sf2_builder

let save m =
  let w = C.writer () in
  M.save (C.midi_sink w) m;
  C.contents w

let load bytes =
  let r = C.reader bytes in
  let m = M.load (C.midi_source r) in
  C.end_of_input r;
  m

let refused bytes = match load bytes with _ -> false | exception C.Invalid _ -> true
let feed m bytes = List.iter (M.byte m) bytes

(* ---------- messages ---------- *)

let sysex body = (0xF0 :: body) @ [ 0xF7 ]

(* Roland DT1 to [address] (three 7-bit bytes) on the MT-32 *)
let dt1 address data =
  let a = [ (address lsr 16) land 0x7F; (address lsr 8) land 0x7F; address land 0x7F ] in
  let sum = List.fold_left ( + ) 0 (a @ data) in
  sysex ([ 0x41; 0x10; 0x16; 0x12 ] @ a @ data @ [ (128 - (sum mod 128)) mod 128 ])

(* 7-bit address arithmetic *)
let at base n =
  let linear = ((base lsr 16) * 128 * 128) + (((base lsr 8) land 0x7F) * 128) + (base land 0x7F) + n in
  ((linear / (128 * 128)) lsl 16) lor (((linear / 128) mod 128) lsl 8) lor (linear mod 128)

let timbre_temp = 0x040000
let patches = 0x050000
let timbres = 0x080000
let system = 0x100000

(* General MIDI: GM System On, master volume, then channel 3's settings;
   it ends inside a note on, running status held *)
let gm_bytes =
  List.concat
    [
      sysex [ 0x7E; 0x7F; 0x09; 0x01 ];
      sysex [ 0x7F; 0x7F; 0x04; 0x01; 0x21; 0x50 ];
      [ 0xB3; 7; 100; 10; 32; 11; 90; 0; 5; 0xC3; 16 ];
      [ 0xB3; 101; 0; 100; 0; 6; 5; 38; 20 ];
      [ 0xE3; 0; 80; 0xA3; 60; 40; 0xD3; 30 ];
      [ 0xB4; 99; 1 ];
      [ 0xB1; 64; 127 ];
      [ 0x93; 60 ];
    ]

(* the test ROM of 256 waves: its made-up timbres only name waves it
   has. Its timbre 4 sounds through the samples taken below; part 1's
   own at power-on is timbre 0. A note-off reaches only a timbre that
   sustains, so the copy below clears its no-sustain byte. *)
let wide = Mt32_rom_builder.wide_rom ()
let mt32_profile = Midi_mt32_rom.profile wide
let rom_timbre = 4
let timbre_size = 246
let padded = 256
let no_sustain_cell = 13

(* MT-32 (part 1 on channel 2): ROM timbre 4, made to sustain, into bank
   M slot 3, a patch naming that slot, the program that takes it, a name
   byte of the timbre temp, master tune, part 8 moved to channel 16, and
   controllers, the hold pedal among them *)
let mt32_bytes =
  List.concat
    [
      dt1 (at timbres (3 * padded))
        (List.init timbre_size (fun k ->
             if k = no_sustain_cell then 0 else Char.code (Midi_mt32_rom.timbres wide).[(rom_timbre * padded) + k]));
      dt1 (at patches (5 * 8)) [ 2; 3; 30 ];
      [ 0xC1; 5 ];
      dt1 (at timbre_temp 1) [ 0x44 ];
      dt1 (at system 0) [ 70 ];
      dt1 (at system 20) [ 15 ];
      [ 0xB1; 11; 100; 1; 20; 64; 127; 101; 0; 100; 0; 6; 12 ];
      [ 0xE1; 0; 96 ];
    ]

(* ---------- saving and reading back ---------- *)

let test_round_trip name kind bytes ~next =
  let m = M.create kind in
  check (name ^ ": power-on reads back") (save (load (save m)) = save m);
  feed m bytes;
  let back = load (save m) in
  check (name ^ ": read back, saves the same") (save back = save m);
  feed m next;
  feed back next;
  check (name ^ ": read back, takes the next bytes the same") (save back = save m);
  let before = save m in
  let copy = M.copy m in
  feed copy bytes;
  feed copy next;
  check (name ^ ": a copy is apart from its source") (save m = before)

let test_round_trips () =
  test_round_trip "GM" M.General_midi gm_bytes ~next:[ 64; 0xB3; 101; 127; 6; 9; 0xF0; 0x7E ];
  test_round_trip "MT-32" (M.Mt32 mt32_profile) mt32_bytes
    ~next:([ 0xC1; 6; 0xC1; 5; 0xB1; 6; 3; 121; 0 ] @ dt1 (at system 13) [ 0 ] @ [ 0xF0; 0x41 ])

(* ---------- the sound module's own settings ---------- *)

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

let rate = Midi_mt32.chip_rate
let gm = Midi_synth.General_midi bank
let mt32 = Midi_synth.Mt32 wide
let sound_samples = 4000

let samples s n =
  List.init n (fun _ ->
      Midi_synth.sample s;
      (Midi_synth.left s, Midi_synth.right s))

let settings_of s = match Midi_synth.settings s with Some m -> m | None -> failwith "a silent module"

(* [note], half the samples, [off], the other half: a held pedal keeps
   the note through [off] *)
let test_module name device bytes ~note ~off =
  let kind = match Midi_synth.kind device with Some k -> k | None -> failwith "a silent device" in
  let machine = M.create kind in
  feed machine bytes;
  let s = Midi_synth.create ~rate ~tick:0 device in
  List.iter (Midi_synth.byte s) bytes;
  let played = List.length bytes in
  ignore (samples s played);
  check (name ^ ": the module's settings once played") (save (settings_of s) = save machine);
  (* started from read-back settings at that tick, then a note *)
  let restored = Midi_synth.create ~rate ~tick:played ~settings:(load (save machine)) device in
  let fresh = Midi_synth.create ~rate ~tick:played device in
  let half = sound_samples / 2 in
  let play s =
    List.iter (Midi_synth.byte s) note;
    let held = samples s half in
    List.iter (Midi_synth.byte s) off;
    held @ samples s half
  in
  let heard = play s in
  check (name ^ ": the note sounds") (List.exists (fun (l, r) -> l <> 0 || r <> 0) heard);
  check (name ^ ": started from the settings, the same samples") (play restored = heard);
  check (name ^ ": at power-on instead, other samples") (play fresh <> heard);
  let seen = save (settings_of s) in
  feed (settings_of s) [ 0xC1; 9; 0xC3; 9 ];
  check (name ^ ": feeding the settings it gave leaves the module's alone") (save (settings_of s) = seen)

let test_kinds () =
  check "silent has no kind" (Midi_synth.kind Midi_synth.Silent = None);
  let other = M.create M.General_midi in
  check "settings of another device are refused"
    (match Midi_synth.create ~rate ~tick:0 ~settings:other mt32 with
     | _ -> false
     | exception Invalid_argument _ -> true)

(* ---------- records past what the settings hold ---------- *)

(* The writer's record with the [nth] value named [what] (from 1)
   replaced by [value], and the strings numbered (from 1) in [strings]
   edited. *)
let crafted ?what ?(nth = 1) ?value ?(strings = []) m =
  let w = C.writer () in
  let values = ref 0 and count = ref 0 in
  let hit w' = match what with Some x when x = w' -> incr values; !values = nth | Some _ | None -> false in
  let sink =
    {
      Midi_state_io.put_int =
        (fun ~what:w' ~lo ~hi n ->
          match value with Some v when hit w' -> C.put w ~what:w' C.any v | Some _ | None -> C.put w ~what:w' (C.range lo hi) n);
      put_byte =
        (fun ~what:w' ~lo ~hi n ->
          match value with
          | Some v when hit w' -> C.put_u8 w ~what:w' C.byte v
          | Some _ | None -> C.put_u8 w ~what:w' (C.range lo hi) n);
      put_string =
        (fun s ->
          incr count;
          C.put_string w (match List.assoc_opt !count strings with Some edit -> edit s | None -> s));
    }
  in
  M.save sink m;
  C.contents w

let set_byte o v s = String.mapi (fun i c -> if i = o then Char.chr v else c) s

(* Strings in the order an MT-32 record writes them: the profile's eight
   tables, then the areas *)
let patch_max_string = 6
let patch_temp_string = 9
let timbre_temp_string = 11
let pan_cell = 9
let pan_max = 14
let bender_range_cell = 4

let test_refused () =
  let gm_m = M.create M.General_midi in
  feed gm_m gm_bytes;
  let mt = M.create (M.Mt32 mt32_profile) in
  feed mt mt32_bytes;
  check "a record cut short" (refused (String.sub (save gm_m) 0 (String.length (save gm_m) - 1)));
  check "another device" (refused (crafted ~what:"MIDI device" ~value:2 gm_m));
  check "a controller past 7 bits" (refused (crafted ~what:"MIDI controller" ~nth:7 ~value:128 gm_m));
  check "a waiting data byte under a one-byte status"
    (refused (crafted ~what:"MIDI running status" ~value:0xC3 gm_m));
  check "running status inside system exclusive" (refused (crafted ~what:"MIDI parser state" ~value:3 gm_m));
  check "the profile's patch maximum past timbre group 3"
    (refused (crafted ~strings:[ (patch_max_string, set_byte 0 4) ] mt));
  check "a pan the patch temp holds" (not (refused (crafted ~strings:[ (patch_temp_string, set_byte pan_cell pan_max) ] mt)));
  check "a pan past it" (refused (crafted ~strings:[ (patch_temp_string, set_byte pan_cell (pan_max + 1)) ] mt));
  check "a patch temp of another size" (refused (crafted ~strings:[ (patch_temp_string, fun s -> s ^ "\000") ] mt));
  check "a timbre temp naming bank M" (refused (crafted ~what:"MT-32 timbre temp source" ~nth:2 ~value:130 mt));
  check "ROM bytes with no ROM timbre named"
    (refused (crafted ~what:"MT-32 timbre temp source" ~nth:2 ~value:(-1) mt));
  let k = Midi_mt32_profile.timbre_cell_max mt32_profile 1 in
  check "a timbre temp byte at its maximum"
    (not (refused (crafted ~strings:[ (timbre_temp_string, set_byte 1 k) ] mt)));
  check "a timbre temp byte past it" (refused (crafted ~strings:[ (timbre_temp_string, set_byte 1 (k + 1)) ] mt));
  check "a bend past any range" (refused (crafted ~what:"MT-32 bend" ~value:1_000_000 mt));
  (* a profile allowing a bender range past 7 bits, and part 1 at 200:
     the bend it makes is saved again *)
  let wide_range =
    load
      (crafted
         ~strings:
           [ (patch_max_string, set_byte bender_range_cell 0xFF); (patch_temp_string, set_byte bender_range_cell 200) ]
         mt)
  in
  feed wide_range [ 0xE1; 0x7F; 0x7F ];
  check "a bend from a range past 7 bits is saved and read back"
    (match save wide_range with
     | s -> ( match load s with back -> save back = s | exception C.Invalid _ -> false)
     | exception C.Unsaveable _ -> false)

let () =
  test_round_trips ();
  test_module "GM" gm gm_bytes ~note:[ 0x91; 60; 100; 0x93; 64; 90 ] ~off:[ 0x81; 60; 0; 0x83; 64; 0 ];
  (* part 1 alone, playing bank M *)
  test_module "MT-32" mt32 mt32_bytes ~note:[ 0x91; 60; 100 ] ~off:[ 0x81; 60; 0 ];
  test_kinds ();
  test_refused ();
  if !failed > 0 then begin
    Printf.eprintf "%d failed\n" !failed;
    exit 1
  end
  else print_endline "MIDI settings (saved, read back, a module's own, refused): all passed"
