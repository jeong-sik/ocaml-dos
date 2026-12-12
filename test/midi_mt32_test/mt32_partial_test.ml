(* RFC 0009 stage 5: one sounding partial (Midi_mt32_partial): pan and
   its sign, the pulse width, a PCM ring partner, note-off, the TVF's
   pitch limit and a held level that follows the volume. *)

open Mt32_fixture
open Mt32_engine
module Partial = Midi_mt32_partial
module B = Mt32_timbre_builder
module T = Midi_mt32_tables

(* [n] samples of a partial started alone; note-off before sample
   [off] if given *)
let play ?(rom = rom) ?off n note =
  let q = Partial.start ~index:0 (Lazy.force rom) note ~pan:7 in
  List.init n (fun k ->
      if Some k = off then Partial.start_decay q;
      Partial.next q)

let partial_pan () =
  let rom = Lazy.force rom in
  let n = B.note [] in
  let at index pan = Partial.start ~index rom n ~pan in
  let one = 1 lsl 13 in
  List.iter
    (fun (index, sign) ->
      let q = at index 6 in
      checki (Printf.sprintf "partial %d left" index) (Partial.left q one) (sign * T.pan_factor 6);
      checki (Printf.sprintf "partial %d right" index) (Partial.right q one) (sign * T.pan_factor 8))
    [ (0, 1); (3, 1); (4, -1); (7, -1); (8, 1); (12, -1); (20, -1); (27, 1); (31, -1) ];
  checki "pan 14 all left" (Partial.right (at 0 14) one) 0;
  checki "pan 0 all right" (Partial.left (at 0 0) one) 0

(* (velocity - 64) x (sensitivity - 7) + width, 0-255. The plain
   partial's velocity moves nothing else; a high cutoff lets the width
   be heard. *)
let pulse () =
  let wave ?(width = 50) velocity sens =
    play 400 (B.note ~velocity [ (B.cutoff, 100); (B.pulse_width, width); (B.pulse_velocity, sens) ])
  in
  check "velocity 64 adds nothing" (wave 64 14 = wave 64 7);
  check "sensitivity 7 adds nothing" (wave 100 7 = wave 64 7);
  check "above both the pulse is wider" (wave 100 14 <> wave 100 7);
  check "width 100 is 255, the top" (wave ~width:100 127 14 = wave ~width:100 64 7)

(* A PCM ring partner reads its words without interpolation
   (LA32WaveGenerator.cpp:439-444). Words alternate loud and silent, so
   without interpolation a steady note takes at most two values. *)
let loudest = 0x7FFF

let pcm_partner () =
  let rom = lazy (Mt32_rom_builder.rom_with_codes (fun i -> if i land 1 = 0 then loudest else 0)) in
  let w = Midi_mt32_rom.wave (Lazy.force rom) 1 in
  let values ring_slave =
    play ~rom 2400 (B.note ~ring_slave ~pcm:w []) |> List.filteri (fun k _ -> k >= 2000) |> List.sort_uniq compare
  in
  check "a ring partner reads the words as they are" (List.length (values true) <= 2);
  check "a partial on its own interpolates" (List.length (values false) > 2)

(* Two partials alike but for a field read only after note-off *)
let parted_by_note_off a b =
  let s fields = play ~off:1000 3000 (B.note ((B.tva_time 4, 100) :: fields)) in
  let x = s a and y = s b in
  let before l = List.filteri (fun k _ -> k < 1000) l and after l = List.filteri (fun k _ -> k >= 1000) l in
  before x = before y && after x <> after y

let note_off () =
  let pitch = [ (B.penv_depth, 10); (B.penv_time 3, 0) ] in
  check "note-off moves the pitch to L4" (parted_by_note_off pitch ((B.penv_level 4, 100) :: pitch));
  let cutoff = [ (B.tvf_depth, 100); (B.tvf_level 3, 100) ] in
  check "note-off moves the cutoff down in T5" (parted_by_note_off ((B.tvf_time 4, 0) :: cutoff) ((B.tvf_time 4, 100) :: cutoff))

(* Above the pitch limit the cutoff is 3584 - pitch / 16 whatever the
   cutoff setting: coarse 96 gives pitch 57613, past it for cutoffs 90
   and 100 alike; coarse 36 gives 37133, under it for both. *)
let pitch_limit () =
  let wave coarse cutoff = play 600 (B.note [ (B.coarse, coarse); (B.cutoff, cutoff) ]) in
  check "a low note: cutoffs 90 and 100 differ" (wave 36 90 <> wave 36 100);
  check "a high note: the pitch limit holds both to one" (wave 96 90 = wave 96 100)

(* The held level moves to the volume each time the pitch updates *)
let follows_volume () =
  let p = engine () in
  on p 60;
  run p 2000;
  let before = fst (peaks p 400) in
  cc p 7 40;
  run p 4000;
  let after = fst (peaks p 400) in
  check (Printf.sprintf "a held note follows the volume (%d to %d)" before after) (after < before / 2)

let run () =
  partial_pan ();
  pulse ();
  pcm_partner ();
  note_off ();
  pitch_limit ();
  follows_volume ()
