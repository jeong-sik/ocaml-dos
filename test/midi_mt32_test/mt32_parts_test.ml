(* RFC 0009 stage 5: what MIDI messages and SysEx do to the parts
   (Midi_mt32_parts): pan, ring pairs, keys, the PCM banks, controllers
   and the SysEx reactions. The rhythm part is in Mt32_rhythm_test. *)

open Mt32_fixture
open Mt32_engine
module Parts = Midi_mt32_parts
module Mem = Midi_mt32_memory
module B = Mt32_timbre_builder

let pan () =
  let p = engine () in
  cc p 10 127;
  checki "CC 10 127 is pan 14" (Mem.patch (Parts.memory p) ~part:0).pan 14;
  on p 60;
  let l, r = peaks p 2000 in
  check "pan 14: left only" (l > 1000 && r = 0);
  let p = engine () in
  cc p 10 15;
  checki "CC 10 15 is pan 1" (Mem.patch (Parts.memory p) ~part:0).pan 1;
  on p 60;
  let l, r = peaks p 2000 in
  check "pan 1 plays as 0: right only" (l = 0 && r > 1000);
  (* a split pair: setting 9 puts the first partial at 4, the second at 14 *)
  let split plays =
    let p = engine ~s:(timbre ~structure:7 ~plays []) () in
    cc p 10 77;
    on p 60;
    peaks p 2000
  in
  let l, r = split 2 in
  check "split second partial: left only" (l > 1000 && r = 0);
  let l, r = split 1 in
  near_rel "split first partial: 4/14 left, 10/14 right" (float l /. float r) (4. /. 10.) 0.01

let ring () =
  (* the second partial ends after L1-L3 for its L4 of 0 *)
  let short x = if x = 1 then [ (B.tva_level 3, 0); (B.tva_time 1, 20); (B.tva_time 2, 20); (B.tva_time 3, 20) ] else [] in
  let play ?(plays = 3) structure =
    let p = engine ~s:(timbre ~structure ~plays ~each:short [ (B.coarse, 48) ]) () in
    on p 60;
    p
  in
  let p = play 9 in
  checks "a ring pair" (show p 0) "60p0,1";
  check "the second ends and takes the first" (until p (fun p -> Parts.sounding p = 0) > 0);
  let p = play 1 in
  check "with the first mixed in the first stays" (until p (fun p -> Parts.sounding p = 1) > 0);
  checks "on its own" (show p 0) "60p0";
  run p 1000;
  checki "still sounding" (Parts.sounding p) 1;
  (* mixed minus ring is the first partial alone, as a lone partial of
     the same timbre plays it *)
  let mixed = samples (play 1) 600 and ringed = samples (play 9) 600 and alone = samples (play ~plays:1 9) 600 in
  let worst = ref 0 in
  List.iteri
    (fun i (l, _) ->
      let lm, _ = List.nth mixed i and lr, _ = List.nth ringed i in
      worst := max !worst (abs (lm - lr - l)))
    alone;
  check (Printf.sprintf "mixed - ring = first alone, within rounding (%d)" !worst) (!worst <= 2);
  check "the ring is not the first alone" (ringed <> alone);
  (* the step the second ends still gives the first, which plays on as
     it would alone; a note that takes the freed partial is not ringed *)
  let p = play 1 and a = play ~plays:1 9 in
  let k = until p (fun p -> Parts.sounding p = 1) in
  run a k;
  check "the step the second ends gives the first" (Parts.left p = Parts.left a && Parts.left a <> 0);
  List.iter
    (fun p ->
      set_timbre p ~part:1 (timbre ~plays:1 []);
      on p ~part:1 72)
    [ p; a ];
  checks "a new note takes the freed partial" (show p 1) "72p1";
  check "and both play as they would alone" (samples p 400 = samples a 400);
  (* a second partial without its first is no ring partner: it follows
     the part volume as any partial does *)
  let second volume =
    let p = engine ~s:(timbre ~structure:9 ~plays:2 []) () in
    cc p 7 volume;
    on p 60;
    fst (peaks p 2000)
  in
  check "a ring structure's second alone follows the volume" (second 127 > second 32)

(* A patch temp write from the key shift on keeps the timbre; one that
   starts at the key shift reloads it, so the test timbre goes back in *)
let shift p v =
  set_patch p ~part:0 key_shift_cell v;
  set_timbre p ~part:0 (timbre ~plays:1 [])

let keys () =
  let p = engine () in
  shift p 0;
  on p 60;
  on p 20;
  checks "key shift -24, folded into 12-108" (show p 0) "36p0 20p1";
  off p 60;
  checks "note-off shifts too" (show p 0) "36r0 20p1";
  on p 36;
  checks "36 shifted is 12, the lowest" (show p 0) "36r0 20p1 12p2";
  let p = engine () in
  shift p 48;
  on p 100;
  checks "key shift +24 folds 124 down" (show p 0) "100p0"

(* A PCM partial: past 128 waves, a waveform above 1 reads the second
   bank. The wide test ROM's wave i starts at word 2048 i; here the
   second bank's words are loud and the first bank's silent. *)
let wave_words = 0x800
let loudest = 0x7FFF

let pcm_bank () =
  let play rom waveform =
    let p = engine ~rom ~s:(timbre ~structure:2 ~plays:1 [ (B.pcm_wave, 1); (B.waveform, waveform) ]) () in
    on p 60;
    let l, _ = peaks p 400 in
    l
  in
  (* a CM-32L lets the waveform reach 3 (the test ROM's maxima stop at 1) *)
  let waveform_max b =
    for x = 0 to 3 do
      Bytes.set_uint8 b (Mt32_rom_builder.wide_map.timbre_max + 14 + (x * Midi_mt32_timbre.partial_size) + B.waveform) 3
    done
  in
  let wide =
    lazy (Mt32_rom_builder.wide_rom ~edit:waveform_max ~code:(fun i -> if i >= 128 * wave_words then loudest else 0) ())
  in
  check "4 waves: waveform 2 plays wave 1" (play rom 0 > 0 && play rom 0 = play rom 2);
  check "256 waves: waveform 0 and 1 play wave 1" (play wide 0 = 0 && play wide 1 = 0);
  check "256 waves: waveform 2 plays wave 129" (play wide 2 > 1000);
  (* a wave past a test ROM's 4 raises before a partial is taken *)
  let p = engine ~s:(timbre ~structure:2 ~plays:1 [ (B.pcm_wave, 100) ]) () in
  check "wave 100 of 4 raises" (match on p 60 with () -> false | exception Invalid_argument _ -> true);
  check "and leaves nothing behind" (Parts.sounding p = 0 && show p 0 = "")

let settings () =
  let p = engine ~s:(timbre ~plays:1 [ (B.tva_time 4, 80) ]) () in
  on p 60;
  cc p 64 127;
  Parts.program p ~part:0 5;
  set_timbre p ~part:0 (timbre ~plays:1 [ (B.tva_time 4, 80) ]);
  checks "a program change releases the part" (show p 0) "60r0";
  on p 61;
  off p 61;
  check "and lifts the pedal" (List.exists (fun (k, s, _) -> k = 61 && s = Midi_mt32_voices.Releasing) (Parts.notes p ~part:0));
  let bender p = (Mem.patch (Parts.memory p) ~part:0).bender_range in
  let p = engine () in
  let before = bender p in
  cc p 6 5;
  checki "data entry needs RPN 0" (bender p) before;
  cc p 101 0;
  cc p 100 0;
  cc p 6 5;
  checki "RPN 0 sets the bender range" (bender p) 5;
  cc p 99 0;
  cc p 6 7;
  checki "an NRPN stops it" (bender p) 5;
  cc p 100 0;
  cc p 6 30;
  checki "at most 24" (bender p) 24;
  let p = engine () in
  cc p 100 1;
  cc p 101 0;
  cc p 6 9;
  checki "RPN 0/1, its LSB sent first, is not the bender range" (bender p) before;
  let p = engine () in
  cc p 101 0;
  cc p 100 0;
  write p 0x7F0000 [];
  cc p 6 9;
  checki "All Reset forgets the RPN" (bender p) before;
  List.iter
    (fun (name, (setting : Mem.setting), top) ->
      let m = Parts.memory (engine ()) in
      Mem.set m ~part:0 setting top;
      check
        (name ^ " up to its top, not past it")
        (match Mem.set m ~part:0 setting (top + 1) with () -> false | exception Invalid_argument _ -> true))
    [ ("bender range", Bender_range, 24); ("level", Level, 100); ("pan", Pan, 14) ];
  (* a bend moves the pitch; with range 0 it does not *)
  let bent ?range v =
    let p = engine () in
    Option.iter
      (fun r ->
        cc p 101 0;
        cc p 100 0;
        cc p 6 r)
      range;
    Parts.bend p ~part:0 v;
    on p 60;
    samples p 800
  in
  let centre = bent 8192 in
  check "a bend moves the pitch" (bent 16383 <> centre);
  check "range 0 bends nothing" (bent ~range:0 16383 = centre);
  (* range 1 at the top: 8191 x 683 / 2^14 = 341, as coarse 61 is to 60 *)
  let tone ?(coarse = 60) f =
    let p = engine ~s:(timbre ~plays:1 [ (B.coarse, coarse) ]) () in
    f p;
    on p 60;
    samples p 800
  in
  let up p =
    cc p 101 0;
    cc p 100 0;
    cc p 6 1;
    Parts.bend p ~part:0 16383
  in
  check "a bend of one semitone is coarse + 1" (tone up = tone ~coarse:61 ignore);
  (* modulation deepens the LFO; 121 sets it back to 0 *)
  let wobble f =
    let p = engine ~s:(timbre ~plays:1 [ (B.lfo_rate, 100); (B.lfo_modulation, 100) ]) () in
    f p;
    on p 60;
    samples p 3000
  in
  let still = wobble ignore in
  check "modulation moves the pitch" (wobble (fun p -> cc p 1 127) <> still);
  check "121 resets it" (wobble (fun p -> cc p 1 127; cc p 121 0) = still);
  (* and expression and the bend *)
  let fresh f =
    let p = engine () in
    f p;
    on p 60;
    samples p 800
  in
  let plain = fresh ignore in
  check "121 resets expression" (fresh (fun p -> cc p 11 20; cc p 121 0) = plain);
  check "121 resets the bend" (fresh (fun p -> Parts.bend p ~part:0 16383; cc p 121 0) = plain);
  let loud v e =
    let p = engine () in
    cc p 7 v;
    cc p 11 e;
    on p 60;
    fst (peaks p 3200)
  in
  check "volume and expression lower the level" (loud 127 127 > loud 64 127 && loud 127 127 > loud 127 64);
  let p = engine () in
  cc p 7 64;
  checki "volume is written into the patch temp" (Mem.patch (Parts.memory p) ~part:0).level 50

let sysex () =
  let s = timbre ~plays:1 [ (B.tva_time 4, 80) ] in
  let p = engine ~s () in
  on p 60;
  on p ~part:1 61;
  cc p 64 127;
  write p 0x7F0000 [];
  checki "All Reset stops every partial at once" (Parts.sounding p) 0;
  set_timbre p ~part:0 s;
  on p 60;
  off p 60;
  (* partials 0 and 1 stopped in that order, so 1 is on top *)
  checks "and lifts the pedal" (show p 0) "60r1";
  let p = engine ~s () in
  on p 60;
  cc p 64 127;
  write p (address system 13) [ 5 ];
  checks "a touched channel releases the part" (show p 0) "60r0";
  on p 62;
  off p 62;
  check "and lifts the pedal" (List.exists (fun (k, s, _) -> k = 62 && s = Midi_mt32_voices.Releasing) (Parts.notes p ~part:0));
  let p = engine ~s () in
  on p 60;
  set_patch p ~part:0 0 1;
  checks "a patch temp write that reloads the timbre releases the part" (show p 0) "60r0";
  let loud master =
    let p = engine () in
    write p (address system 22) [ master ];
    on p 60;
    fst (peaks p 3200)
  in
  check "master volume lowers the level" (loud 100 > loud 50)

let run () =
  pan ();
  ring ();
  keys ();
  pcm_bank ();
  settings ();
  sysex ()
