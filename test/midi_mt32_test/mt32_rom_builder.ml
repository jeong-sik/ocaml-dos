(* ROM-shaped bytes built by the tests; no ROM is read from disk (RFC
   0009). The layouts are made up: tables at addresses of their own, an
   uncompressed bank A, compressed banks B and rhythm with every mute
   pattern. [map] is an early MT-32's shape (4 waves, 30 rhythm
   timbres); [wide_map] a CM-32L's (256 waves, 64 rhythm timbres, a
   1 MB PCM ROM). The maxima follow the ranges in the comments of
   Munt's Structures.h; the power-on values are test numbers, not a
   real ROM's. *)

module R = Midi_mt32_rom

let map : R.map =
  {
    pcm_table = 0x0100;
    pcm_count = 4;
    bank_a = { at = 0x0200; offset = 0; compressed = false };
    bank_b = { at = 0x0280; offset = 0x1000; compressed = true };
    rhythm_bank = 0x0300;
    rhythm_timbres = Thirty;
    rhythm_keys = 0x0400;
    reserve = 0x0560;
    pan = 0x0570;
    programs = 0x0580;
    rhythm_max = 0x0590;
    patch_max = 0x05A0;
    system_max = 0x05B0;
    timbre_max = 0x05D0;
  }

let wide_map = { map with pcm_table = 0x0620; pcm_count = 256; rhythm_timbres = Sixty_four }
let mute_max = 15
let common_max = List.init 10 (fun _ -> 127) @ [ 12; 12; mute_max; 1 ]

let partial_max =
  [ 96; 100; 16; 1; 1; 127; 100; 14 ] (* wave generator *)
  @ [ 10; 100; 4; 100; 100; 100; 100; 100; 100; 100; 100; 100 ] (* pitch envelope *)
  @ [ 100; 100; 100 ] (* pitch LFO *)
  @ [ 100; 30; 14; 127; 14; 100; 100; 4; 4; 100; 100; 100; 100; 100; 100; 100; 100; 100 ] (* TVF *)
  @ [ 100; 100; 127; 12; 127; 12; 4; 4; 100; 100; 100; 100; 100; 100; 100; 100; 100 ] (* TVA *)

let timbre_max = common_max @ partial_max
let patch_max = [ 3; 63; 48; 100; 24; 3; 1; 0; 100; 14; 0; 0; 0; 0; 0; 0 ]
let rhythm_max = [ 94; 100; 14; 1 ]
let system_max = [ 127; 3; 7; 7 ] @ List.init 9 (fun _ -> 32) @ List.init 9 (fun _ -> 16) @ [ 100 ]
let reserve = [ 3; 10; 6; 4; 3; 0; 0; 0; 6 ]
let pan = [ 7; 0; 14; 3; 11; 4; 10; 7; 9 ]
let programs = [ 0; 70; 3; 127; 64; 63; 1; 100 ]

(* position, length code and loop bit, pitch *)
let waves = [ (0x00, 0x00, 0x1234); (0x01, 0xB0, 0xABCD); (0x7F, 0x00, 0x0001); (0x10, 0x60, 0x0F00) ]

(* the wide map's 256 waves: 0x800 words each, back to back, the last
   ending on the last word of 512 K *)
let wide_wave i = (i, (if i land 1 = 1 then 0x80 else 0), i * 3)
let waves_of (m : R.map) = if m.pcm_count = List.length waves then waves else List.init m.pcm_count wide_wave
let rhythm_count_of (m : R.map) = match m.rhythm_timbres with Thirty -> 30 | Sixty_four -> 64

let a_at = 0x1000
let b_at = 0x5000
let rhythm_at = 0x8000
let keys = 85

(* Made-up source bytes, many above their maxima. *)
let source ~timbre ~cell = ((timbre * 37) + (cell * 11) + 5) mod 128
let partial_source ~timbre ~stored ~cell = ((timbre * 37) + (stored * 53) + (cell * 11) + 1) mod 128
(* the last bank B timbre's mute byte, 50h, is above its maximum: the
   device reads 15 *)
let b_mute i = if i = 63 then 0x50 else i mod 16
let rhythm_mute i = (i * 7) mod 16
let key_byte ~key ~cell = ((key * 3) + (cell * 41)) mod 128

let common ~timbre ~mute = List.init 14 (fun c -> if c = 12 then mute else source ~timbre ~cell:c)
let partial ~timbre ~stored = List.init 58 (fun c -> partial_source ~timbre ~stored ~cell:c)
let popcount n = List.length (List.filter (fun b -> (n lsr b) land 1 = 1) [ 0; 1; 2; 3 ])

(* A compressed timbre stores partial 0 and each later partial whose
   mute bit is set, the mute byte read as lowered to its maximum. *)
let stored ~mute = 1 + popcount ((min mute mute_max) land 0b1110)
let compressed ~timbre ~mute = common ~timbre ~mute @ List.concat (List.init (stored ~mute) (fun k -> partial ~timbre ~stored:k))

let uncompressed ~timbre =
  common ~timbre ~mute:(source ~timbre ~cell:12) @ List.concat (List.init 4 (fun k -> partial ~timbre ~stored:k))

let put b at l = List.iteri (fun i v -> Bytes.set_uint8 b (at + i) v) l
let put_word b at w = put b at [ w land 0xFF; w lsr 8 ]

let control ?(map = map) ?(edit = fun (_ : Bytes.t) -> ()) () =
  let b = Bytes.make R.control_window '\000' in
  List.iteri
    (fun i (pos, len, pitch) -> put b (map.pcm_table + (4 * i)) [ pos; len; pitch land 0xFF; pitch lsr 8 ])
    (waves_of map);
  for i = 0 to 63 do
    let at = a_at + (i * R.timbre_size) in
    put_word b (map.bank_a.at + (2 * i)) (at - map.bank_a.offset);
    put b at (uncompressed ~timbre:i)
  done;
  let at = ref b_at in
  for i = 0 to 63 do
    put_word b (map.bank_b.at + (2 * i)) (!at - map.bank_b.offset);
    let t = compressed ~timbre:(64 + i) ~mute:(b_mute i) in
    put b !at t;
    at := !at + List.length t
  done;
  let at = ref rhythm_at in
  for i = 0 to rhythm_count_of map - 1 do
    put_word b (map.rhythm_bank + (2 * i)) !at;
    let t = compressed ~timbre:(192 + i) ~mute:(rhythm_mute i) in
    put b !at t;
    at := !at + List.length t
  done;
  put b map.rhythm_keys (List.init (keys * 4) (fun n -> key_byte ~key:(n / 4) ~cell:(n mod 4)));
  put b map.reserve reserve;
  put b map.pan pan;
  put b map.programs programs;
  put b map.rhythm_max rhythm_max;
  put b map.patch_max patch_max;
  put b map.system_max system_max;
  put b map.timbre_max timbre_max;
  edit b;
  Bytes.to_string b

(* 256 K words (512 K for the wide map); word [i] below 65536 is the
   byte pair (i / 256, i mod 256), so the first 64 K words hold every
   pair once. *)
let pcm_bytes = 0x80000
let wide_pcm_bytes = 0x100000

let pcm_pair i = if i < 0x10000 then (i lsr 8, i land 0xFF) else ((i * 7) land 0xFF, (i * 13) land 0xFF)

let pcm ?(bytes = pcm_bytes) () =
  String.init bytes (fun n ->
      let s, c = pcm_pair (n / 2) in
      Char.chr (if n mod 2 = 0 then s else c))

(* The bytes that hold word [w], the inverse of the ROM's bit order *)
let shuffled w =
  let s = (((w lsr 15) land 1) lsl 7) lor ((w lsr 7) land 0x7F) in
  let c = ((w land 1) lsl 7) lor (((w lsr 14) land 1) lsl 6) lor ((w lsr 1) land 0x3F) in
  (s, c)

(* A PCM ROM whose word [i] is [code i] *)
let pcm_of_codes ?(bytes = pcm_bytes) code =
  String.init bytes (fun n ->
      let s, c = shuffled (code (n / 2)) in
      Char.chr (if n mod 2 = 0 then s else c))

let known_of ?(model = R.Mt32) ?(pcm_model = R.Mt32) ?(map = map) ~control ~pcm () : R.known =
  {
    controls = [ (Midi_sha1.digest control, { R.name = "test ROM"; model; map }) ];
    pcms = [ (Midi_sha1.digest pcm, pcm_model) ];
  }

let the_control = lazy (control ())
let the_pcm = lazy (pcm ())
let the_known = lazy (known_of ~control:(Lazy.force the_control) ~pcm:(Lazy.force the_pcm) ())

let rom () =
  match R.load ~known:(Lazy.force the_known) ~control:(Lazy.force the_control) ~pcm:(Lazy.force the_pcm) with
  | Ok t -> t
  | Error e -> failwith (R.error_message e)

(* The test control ROM with a PCM ROM of chosen words *)
let rom_with_codes code =
  let control = Lazy.force the_control and pcm = pcm_of_codes code in
  match R.load ~known:(known_of ~control ~pcm ()) ~control ~pcm with
  | Ok t -> t
  | Error e -> failwith (R.error_message e)

(* [code] gives the PCM words as rom_with_codes does *)
let wide_rom ?(map = wide_map) ?edit ?code () =
  let control = control ~map ?edit () in
  let pcm =
    match code with Some c -> pcm_of_codes ~bytes:wide_pcm_bytes c | None -> pcm ~bytes:wide_pcm_bytes ()
  in
  match R.load ~known:(known_of ~model:Cm32l ~pcm_model:Cm32l ~map ~control ~pcm ()) ~control ~pcm with
  | Ok t -> t
  | Error e -> failwith (R.error_message e)
