(* RFC 0009 stage 5: the partials and notes (Midi_mt32_voices) as the
   parts play them: the free stack, note order, the same-key cut,
   note-off and the pedal. The notes cut when partials run out are in
   Mt32_cutting_test. *)

open Mt32_fixture
open Mt32_engine
module Parts = Midi_mt32_parts
module B = Mt32_timbre_builder

let a_note () =
  let p = engine () in
  on p 60;
  checks "a note takes partial 0" (show p 0) "60p0";
  checki "one partial" (Parts.sounding p) 1;
  let l, r = peaks p 3200 in
  (* power-on pan 7 of part 0 plays as 6: 6/14 left, 8/14 right *)
  check "it sounds" (l > 1000);
  check "more right than left at pan 6" (r > l);
  off p 60;
  checks "note-off releases it" (show p 0) "60r0";
  check "T5 0 ends it at once" (let k = until p (fun p -> Parts.sounding p = 0) in k > 0 && k < 16);
  checks "and the note is gone" (show p 0) "";
  checki "silent" (snd (peaks p 10)) 0

let order () =
  let p = engine () in
  List.iter (on p) [ 60; 61; 62; 63; 64 ];
  checks "partials from 0 up" (show p 0) "60p0 61p1 62p2 63p3 64p4";
  off p 61;
  ignore (until p (fun p -> Parts.sounding p = 4));
  on p 70;
  checks "a stopped partial goes first" (show p 0) "60p0 62p2 63p3 64p4 70p1";
  (* assign mode 1 and 3 put a note in front *)
  let p = engine () in
  set_patch p ~part:0 assign_cell 1;
  List.iter (on p) [ 60; 61 ];
  checks "assign mode 1 in front" (show p 0) "61p1 60p0"

let cuts () =
  let p = engine () in
  on p 60;
  run p 100;
  on p 60;
  check "the same key cuts the note" (Parts.aborting p);
  checks "which still holds its partial" (show p 0) "60p0";
  on p 62;
  checks "nothing plays while it falls" (show p 0) "60p0";
  let k = until p (fun p -> not (Parts.aborting p)) in
  check (Printf.sprintf "it falls fast (%d samples)" k) (k > 0 && k < 200);
  checks "and is gone" (show p 0) "";
  on p 60;
  checks "the note-on played again" (show p 0) "60p0";
  let p = engine () in
  set_patch p ~part:0 assign_cell 2;
  on p 60;
  on p 60;
  check "assign mode 2 cuts nothing" (not (Parts.aborting p));
  checks "two notes on one key" (show p 0) "60p0 60p1"

(* A ring pair whose first partial ends first: the first goes on the
   free stack, then its second on top (Partial.cpp:132-157), so the
   next note takes the second's partial *)
let ring_stop_order () =
  let first_short x = if x = 0 then [ (B.tva_level 3, 0); (B.tva_time 1, 20); (B.tva_time 2, 20); (B.tva_time 3, 20) ] else [] in
  let p = engine ~s:(timbre ~structure:9 ~plays:3 ~each:first_short []) () in
  set_timbre p ~part:1 (timbre ~plays:1 []);
  on p 60;
  ignore (until p (fun p -> Parts.sounding p = 0));
  on p ~part:1 72;
  checks "the second, stopped last, goes first" (show p 1) "72p1"

let pedal () =
  let s = timbre ~plays:1 [ (B.tva_time 4, 80) ] in
  let p = engine ~s () in
  on p 60;
  cc p 64 127;
  off p 60;
  on p 61;
  off p 61;
  checks "the pedal holds" (show p 0) "60h0 61h1";
  cc p 64 0;
  checks "lifting it releases" (show p 0) "60r0 61r1";
  let p = engine ~s () in
  on p 60;
  cc p 64 64;
  cc p 123 0;
  checks "all notes off under the pedal holds" (show p 0) "60h0";
  cc p 121 0;
  checks "121 lifts the pedal" (show p 0) "60r0";
  let p = engine ~s () in
  on p 60;
  cc p 64 127;
  cc p 124 0;
  checks "124 lifts the pedal, then all notes off" (show p 0) "60r0";
  on p 61;
  off p 61;
  checks "and the pedal stays up" (show p 0) "60r0 61r1";
  let p = engine ~s () in
  on p 60;
  cc p 64 127;
  cc p 127 0;
  checks "127 does as 124" (show p 0) "60r0";
  let p = engine ~s:(timbre ~plays:1 ~sustains:false [ (B.tva_time 4, 80) ]) () in
  on p 60;
  off p 60;
  checks "a note that does not sustain ignores note-off" (show p 0) "60p0";
  cc p 123 0;
  checks "and all notes off" (show p 0) "60p0"

(* Notes on one key (assign mode 2 cuts nothing) *)
let one_key () =
  let s = timbre ~plays:1 [ (B.tva_time 4, 80) ] in
  let two () =
    let p = engine ~s () in
    set_patch p ~part:0 assign_cell 2;
    p
  in
  let p = two () in
  on p 60;
  on p 60;
  off p 60;
  checks "note-off releases the first note of the key" (show p 0) "60r0 60p1";
  let p = two () in
  cc p 64 127;
  on p 60;
  off p 60;
  on p 60;
  off p 60;
  checks "a held note is passed over for the next" (show p 0) "60h0 60h1";
  cc p 123 0;
  checks "all notes off leaves held notes held" (show p 0) "60h0 60h1";
  on p 62;
  cc p 64 0;
  checks "lifting the pedal releases the held notes only" (show p 0) "60r0 60r1 62p2";
  (* a muted timbre plays nothing and cuts nothing (Part.cpp:495-500) *)
  let p = engine ~s () in
  on p 60;
  set_timbre p ~part:0 (timbre ~plays:0 []);
  on p 60;
  check "a muted timbre cuts nothing" ((not (Parts.aborting p)) && show p 0 = "60p0")

let run () =
  a_note ();
  order ();
  cuts ();
  ring_stop_order ();
  pedal ();
  one_key ()
