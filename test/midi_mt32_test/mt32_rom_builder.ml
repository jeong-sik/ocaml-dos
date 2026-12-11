(* ROM-shaped bytes built by the tests; no ROM is read from disk (RFC
   0009). The layout is made up: tables at addresses of its own, four
   PCM waves, an uncompressed bank A, compressed banks B and rhythm with
   every mute pattern. The maxima follow the ranges in the comments of
   Munt's Structures.h; the power-on values are test numbers, not a real
   ROM's. *)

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

let common_max = List.init 10 (fun _ -> 127) @ [ 12; 12; 15; 1 ]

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

let a_at = 0x1000
let b_at = 0x5000
let rhythm_at = 0x8000
let rhythm_count = 30
let keys = 85

(* Made-up source bytes, many above their maxima. *)
let source ~timbre ~cell = ((timbre * 37) + (cell * 11) + 5) mod 128
let partial_source ~timbre ~stored ~cell = ((timbre * 37) + (stored * 53) + (cell * 11) + 1) mod 128
let b_mute i = i mod 16
let rhythm_mute i = (i * 7) mod 16
let key_byte ~key ~cell = ((key * 3) + (cell * 41)) mod 128

let common ~timbre ~mute = List.init 14 (fun c -> if c = 12 then mute else source ~timbre ~cell:c)
let partial ~timbre ~stored = List.init 58 (fun c -> partial_source ~timbre ~stored ~cell:c)
let popcount n = List.length (List.filter (fun b -> (n lsr b) land 1 = 1) [ 0; 1; 2; 3 ])

(* A compressed timbre stores partial 0 and each later partial whose
   mute bit is set. *)
let stored ~mute = 1 + popcount (mute land 0b1110)
let compressed ~timbre ~mute = common ~timbre ~mute @ List.concat (List.init (stored ~mute) (fun k -> partial ~timbre ~stored:k))

let uncompressed ~timbre =
  common ~timbre ~mute:(source ~timbre ~cell:12) @ List.concat (List.init 4 (fun k -> partial ~timbre ~stored:k))

let put b at l = List.iteri (fun i v -> Bytes.set_uint8 b (at + i) v) l
let put_word b at w = put b at [ w land 0xFF; w lsr 8 ]

let control ?(edit = fun (_ : Bytes.t) -> ()) () =
  let b = Bytes.make R.control_window '\000' in
  List.iteri (fun i (pos, len, pitch) -> put b (map.pcm_table + (4 * i)) [ pos; len; pitch land 0xFF; pitch lsr 8 ]) waves;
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
  for i = 0 to rhythm_count - 1 do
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

(* 256 K words; word [i] below 65536 is the byte pair (i / 256, i mod 256),
   so the first 64 K words hold every pair once. *)
let pcm_bytes = 0x80000

let pcm () =
  String.init pcm_bytes (fun n ->
      let i = n / 2 in
      Char.chr
        (if i < 0x10000 then if n mod 2 = 0 then i lsr 8 else i land 0xFF
         else if n mod 2 = 0 then (i * 7) land 0xFF
         else (i * 13) land 0xFF))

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
