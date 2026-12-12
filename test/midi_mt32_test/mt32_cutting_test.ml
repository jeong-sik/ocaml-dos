(* RFC 0009 stage 5: the notes cut when partials run out
   (Midi_mt32_voices, PartialManager.cpp:233-311): reserves, the order
   of the parts and of the notes in a part. *)

open Mt32_fixture
open Mt32_engine
module Parts = Midi_mt32_parts
module B = Mt32_timbre_builder

(* A note released before its first sample ends at once, its level
   still 0; the tests let notes sound this long first *)
let settle = 100

(* Part [busy] fills all 32 partials, keys from 30 *)
let full ?(reserve = [ 0; 0; 0; 0; 0; 0; 0; 0; 0 ]) ?(busy = 0) ?(slow = false) () =
  let s = timbre ~plays:1 (if slow then [ (B.tva_time 4, 80) ] else []) in
  let p = engine ~s () in
  set_reserve p reserve;
  for k = 0 to 31 do
    on p ~part:busy (30 + k)
  done;
  run p settle;
  p

let after_cut p ~part key =
  check "a cut" (Parts.aborting p);
  ignore (until p (fun p -> not (Parts.aborting p)));
  on p ~part key

let reserve () =
  (* a releasing note of a part over its reserve goes first *)
  let p = full ~slow:true () in
  off p 40;
  on p ~part:2 80;
  after_cut p ~part:2 80;
  check "the releasing note went" (not (List.exists (fun (k, _, _) -> k = 40) (Parts.notes p ~part:0)));
  checks "the new note plays" (show p 2) "80p10";
  (* a part with no reserve takes nothing *)
  let p = full () in
  on p ~part:2 80;
  check "no reserve: dropped" ((not (Parts.aborting p)) && show p 2 = "");
  (* a part within its reserve cuts from the highest part over its own *)
  let p = full ~reserve:[ 0; 0; 1; 0; 0; 0; 0; 0; 0 ] () in
  off p 61;
  ignore (until p (fun p -> Parts.sounding p = 31));
  on p ~part:1 70;
  on p ~part:2 80;
  after_cut p ~part:2 80;
  checks "part 1 over its reserve lost its note" (show p 1) "";
  checki "part 0 kept all of its" (List.length (Parts.notes p ~part:0)) 31;
  (* a held note goes before the first *)
  let p = full () in
  cc p 64 127;
  off p 45;
  checks "held" (let _, s, _ = List.nth (Parts.notes p ~part:0) 15 in if s = Midi_mt32_voices.Held then "h" else "?") "h";
  set_reserve p [ 0; 0; 1; 0; 0; 0; 0; 0; 0 ];
  on p ~part:2 80;
  after_cut p ~part:2 80;
  check "the held note went" (not (List.exists (fun (k, _, _) -> k = 45) (Parts.notes p ~part:0)));
  check "the first stayed" (List.exists (fun (k, _, _) -> k = 30) (Parts.notes p ~part:0));
  (* assign mode 1 past the reserve: dropped *)
  let p = full () in
  set_patch p ~part:0 assign_cell 1;
  on p 90;
  check "assign mode 1 over its reserve: dropped" ((not (Parts.aborting p)) && Parts.sounding p = 32);
  (* a part full within its reserve cuts its own first note *)
  let p = full ~reserve:[ 32; 0; 0; 0; 0; 0; 0; 0; 0 ] () in
  on p 90;
  after_cut p ~part:0 90;
  check "its own first note went" (not (List.exists (fun (k, _, _) -> k = 30) (Parts.notes p ~part:0)));
  check "the new one plays" (List.exists (fun (k, _, _) -> k = 90) (Parts.notes p ~part:0))

let count p part = List.length (Parts.notes p ~part)

(* The rhythm part's keys from 24 play timbre memory 0, one partial
   with a slow release *)
let drums p n =
  write p timbre_memory (codes (timbre ~plays:1 [ (B.tva_time 4, 100) ]));
  write p (address rhythm_setup 0) (List.concat (List.init n (fun _ -> [ 0; 100; 7; 0 ])));
  for k = 0 to n - 1 do
    on p ~part:8 (24 + k)
  done

(* Who is over the reserve, and in which order the parts are looked at *)
let reserve_edges () =
  (* a part holding just its reserve is not over it *)
  let p = engine () in
  set_reserve p [ 0; 1; 1; 0; 0; 0; 0; 0; 0 ];
  on p ~part:1 70;
  for k = 0 to 30 do
    on p (30 + k)
  done;
  on p ~part:2 80;
  after_cut p ~part:2 80;
  checks "part 1 at its reserve kept its note" (show p 1) "70p0";
  checki "part 0 over its reserve lost one" (count p 0) 30;
  (* the rhythm part comes after part 0 *)
  let p = engine () in
  set_reserve p [ 0; 0; 1; 0; 0; 0; 0; 0; 0 ];
  drums p 16;
  for k = 0 to 15 do
    on p (30 + k)
  done;
  on p ~part:2 80;
  after_cut p ~part:2 80;
  check "part 0 loses a note before the rhythm part" (count p 0 = 15 && count p 8 = 16);
  (* and is cut when it alone is over *)
  let p = engine () in
  set_reserve p [ 0; 16; 1; 0; 0; 0; 0; 0; 0 ];
  drums p 16;
  for k = 0 to 15 do
    on p ~part:1 (30 + k)
  done;
  on p ~part:2 80;
  after_cut p ~part:2 80;
  check "the rhythm part over its reserve loses a note" (count p 8 = 15 && count p 1 = 16);
  (* releasing notes do not count against the part's own reserve: within
     it, the rhythm part over its reserve is cut, not part 0's own *)
  let p = engine ~s:(timbre ~plays:1 [ (B.tva_time 4, 80) ]) () in
  set_reserve p [ 2; 0; 0; 0; 0; 0; 0; 0; 0 ];
  drums p 30;
  on p 60;
  on p 61;
  run p settle;
  off p 60;
  off p 61;
  on p 62;
  after_cut p ~part:0 62;
  checks "part 0 kept its releasing notes" (show p 0) "60r30 61r31 62p0";
  checki "the rhythm part lost one" (count p 8) 29;
  (* a note needing more than its part's reserve, with no other part
     over, is dropped rather than cutting its own part *)
  let p = engine () in
  set_reserve p [ 1; 31; 0; 0; 0; 0; 0; 0; 0 ];
  for k = 0 to 30 do
    on p ~part:1 (30 + k)
  done;
  on p 60;
  set_timbre p ~part:0 (timbre ~plays:3 []);
  on p 70;
  check "two partials past a reserve of 1: dropped" ((not (Parts.aborting p)) && show p 0 = "60p31")

let state_of p part key = List.filter_map (fun (k, s, _) -> if k = key then Some s else None) (Parts.notes p ~part)

(* Two cutting steps leave the rhythm part out (PartialManager.cpp:257
   and 274): releasing notes over their reserve are looked for in parts
   7-0 only, and a melodic part past its own reserve looks from part 7
   down to itself. *)
let rhythm_left_out () =
  let p = engine () in
  set_reserve p [ 1; 0; 0; 0; 0; 0; 0; 0; 0 ];
  drums p 32;
  run p settle;
  off p ~part:8 30;
  on p 60;
  after_cut p ~part:0 60;
  check "a melodic note within its reserve cuts the first rhythm note" (state_of p 8 24 = []);
  check "not the releasing one" (state_of p 8 30 <> []);
  let p = engine () in
  set_reserve p [ 0; 0; 0; 0; 0; 0; 0; 0; 0 ];
  drums p 32;
  run p settle;
  on p ~part:2 60;
  check "past its reserve with only the rhythm part over: dropped"
    ((not (Parts.aborting p)) && show p 2 = "" && count p 8 = 32)

let run () =
  reserve ();
  reserve_edges ();
  rhythm_left_out ()
