(* RFC 0009 stage 5: the rhythm part (Midi_mt32_parts): its keys and
   their setup, the rhythm timbre limits and the 70/71 cuts. *)

open Mt32_fixture
open Mt32_engine
module Parts = Midi_mt32_parts

let rhythm () =
  let p = engine () in
  write p timbre_memory (codes (timbre ~plays:1 []));
  let drum key t = write p (address rhythm_setup ((key - 24) * 4)) [ t; 100; 7; 0 ] in
  drum 40 0;
  on p ~part:8 40;
  checks "a rhythm key plays its timbre" (show p 8) "40p0";
  let edge = engine () in
  write edge timbre_memory (codes (timbre ~plays:1 []));
  List.iter (fun key -> write edge (address rhythm_setup ((key - 24) * 4)) [ 0; 100; 7; 0 ]; on edge ~part:8 key) [ 24; 108 ];
  checks "keys 24 and 108 play" (show edge 8) "24p0 108p1";
  on p ~part:8 23;
  on p ~part:8 109;
  drum 42 94;
  on p ~part:8 42;
  checks "outside 24-108 and past 30 rhythm timbres: silent" (show p 8) "40p0";
  (* the rhythm part's key shift does not move its keys *)
  set_patch p ~part:8 key_shift_cell 30;
  off p ~part:8 40;
  checks "a rhythm note-off ignores the key shift" (show p 8) "40r0";
  (* a rhythm key's own level and pan *)
  let drum_peaks level pan =
    let p = engine () in
    write p timbre_memory (codes (timbre ~plays:1 []));
    write p (address rhythm_setup ((40 - 24) * 4)) [ 0; level; pan; 0 ];
    on p ~part:8 40;
    peaks p 2000
  in
  let l, r = drum_peaks 100 14 in
  check "a rhythm key at pan 14: left only" (l > 1000 && r = 0);
  let l0, r0 = drum_peaks 100 0 in
  check "at pan 0: right only" (l0 = 0 && r0 > 1000);
  check "its level lowers it" (fst (drum_peaks 50 14) < l);
  (* With 30 rhythm timbres, 222-251 repeat 192-221. Here rhythm timbre
     0 reads timbre 1's bytes so that it plays; the setup's 94 (timbre
     222, its repeat) is still past the 30 and silent. 256 waves, for
     the PCM partials of the ROM's timbres. *)
  let map = { Mt32_rom_builder.wide_map with rhythm_timbres = Thirty } in
  let mirrored =
    lazy (Mt32_rom_builder.wide_rom ~map ~edit:(fun b -> Bytes.blit b (map.rhythm_bank + 2) b map.rhythm_bank 2) ())
  in
  let p = engine ~rom:mirrored () in
  let drum key t = write p (address rhythm_setup ((key - 24) * 4)) [ t; 100; 7; 0 ] in
  List.iter2 drum [ 40; 41; 42 ] [ 64; 93; 94 ];
  List.iter (fun k -> on p ~part:8 k) [ 40; 41; 42 ];
  checks "64 and 93 play, 94 does not" (String.concat " " (List.map (fun (k, _, _) -> string_of_int k) (Parts.notes p ~part:8))) "40 41";
  (* 64 rhythm timbres, the setup's limit raised to 127. Their partials
     may name any of 256 PCM waves. *)
  let p = engine ~rom:open_drums () in
  let drum key t = write p (address rhythm_setup ((key - 24) * 4)) [ t; 100; 7; 0 ] in
  drum 40 127;
  on p ~part:8 40;
  checks "timbre 127 is none" (show p 8) "";
  drum 40 126;
  on p ~part:8 40;
  check "126 plays from the rhythm bank" (show p 8 <> "");
  drum 50 71;
  drum 51 70;
  on p ~part:8 50;
  check "timbre 71 plays on key 0" (List.exists (fun (k, s, _) -> k = 0 && s = Midi_mt32_voices.Playing) (Parts.notes p ~part:8));
  on p ~part:8 51;
  check "timbre 70 releases it" (List.exists (fun (k, s, _) -> k = 0 && s = Midi_mt32_voices.Releasing) (Parts.notes p ~part:8));
  check "and plays on key 1" (List.exists (fun (k, _, _) -> k = 1) (Parts.notes p ~part:8));
  let state p key = List.filter_map (fun (k, s, _) -> if k = key then Some s else None) (Parts.notes p ~part:8) in
  let p = engine ~rom:open_drums () in
  let drum key t = write p (address rhythm_setup ((key - 24) * 4)) [ t; 100; 7; 0 ] in
  drum 50 71;
  drum 52 71;
  on p ~part:8 50;
  on p ~part:8 52;
  check "a second 71 releases the first" (List.hd (state p 0) = Midi_mt32_voices.Releasing);
  let p = engine ~rom:open_drums () in
  let drum key t = write p (address rhythm_setup ((key - 24) * 4)) [ t; 100; 7; 0 ] in
  drum 50 71;
  on p ~part:8 50;
  cc p ~part:8 64 127;
  off p ~part:8 0;
  check "a note-off on key 0 releases 71 under the pedal" (state p 0 = [ Midi_mt32_voices.Releasing ])

let run () = rhythm ()
