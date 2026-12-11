(* RFC 0009 stage 3: reading a SoundFont 2 bank. What chapter 7 calls
   structurally unsound is refused; what it says to ignore is dropped
   and the rest still plays. *)

open Gm_fixture

let one_preset ?(bank = 0) ?(program = 0) inst = { B.bank; program; p_global = None; p_zones = [ B.zone inst ] }
let one_inst ?global zones = { B.i_global = global; i_zones = zones }
let lz ?after target = B.zone ~gens:[ loop_mode ] ?after target

let test_structure () =
  checki "presets" (Array.length (S.presets bank)) (List.length presets);
  checki "instruments" (Array.length (S.instruments bank)) (List.length instruments);
  checki "samples" (Array.length (S.samples bank)) (List.length samples);
  check "bank 128 program 0 is found" (S.find_preset bank ~bank:128 ~program:0 <> None);
  check "bank 0 program 9 is not" (S.find_preset bank ~bank:0 ~program:9 = None);
  let i6 = (S.instruments bank).(6) in
  check "a first zone without a sample is global" (i6.global <> None && Array.length i6.zones = 2);
  let b =
    parse_or_fail
      (B.build samples
         [ one_inst [ zone 0; B.global ~gens:[ (S.gen_attenuation, 100) ] (); zone 1 ] ]
         [ one_preset 0 ])
  in
  let i0 = (S.instruments b).(0) in
  check "a later zone without a sample is ignored" (i0.global = None && Array.length i0.zones = 2);
  let b = parse_or_fail (B.build samples [ one_inst [ lz ~after:[ (S.gen_attenuation, 960) ] 0 ] ] [ one_preset 0 ]) in
  close "a generator after the sample is ignored" (steady_level ~b 60) settled ~rel:5e-3;
  (* 100 modulators of distinct identities, then one identical to the
     first with another amount: the first 64 stay, the first with the
     later amount *)
  let to_pan src amount = B.modulator src S.gen_pan amount in
  let mods = List.init 100 (fun i -> to_pan i 1) @ [ to_pan 0 7 ] in
  let b = parse_or_fail (B.build samples [ one_inst [ B.zone ~mods 0 ] ] [ one_preset 0 ]) in
  let kept = (S.instruments b).(0).zones.(0).mods in
  checki "a zone keeps 64 modulators" (List.length kept) S.mods_per_zone;
  checki "the first of them in the file" (List.nth kept (S.mods_per_zone - 1)).source (S.mods_per_zone - 1);
  checki "an identical later one replaces the first in its place" (List.hd kept).amount 7;
  (* 7.4, 7.8: within a zone the transform is not part of the identity *)
  let cc1 = 0x80 lor 1 and absolute = 2 in
  let mods = [ B.modulator cc1 S.gen_filter_fc (-1000); B.modulator ~transform:absolute cc1 S.gen_filter_fc 500 ] in
  let b = parse_or_fail (B.build samples [ one_inst [ B.zone ~mods 0 ] ] [ one_preset 0 ]) in
  (match (S.instruments b).(0).zones.(0).mods with
   | [ m ] -> checki "a second modulator of another transform replaces the first" m.transform absolute
   | l -> checki "a second modulator of another transform replaces the first" (List.length l) 1);
  (* 7.5, 7.9: of two generators of a kind the first is ignored *)
  let gens = List.init 1000 (fun i -> (S.gen_pan, i - 500)) in
  let b = parse_or_fail (B.build samples [ one_inst [ B.zone ~gens 0 ] ] [ one_preset 0 ]) in
  (match (S.instruments b).(0).zones.(0).gens with
   | [ (g, v) ] ->
     checki "1000 pans keep pan" g S.gen_pan;
     checki "1000 pans keep one, the last" v 499
   | l -> checki "1000 pans keep one, the last" (List.length l) 1)

let test_refused () =
  refused "an empty file is refused" "";
  refused "a cut file is refused" (String.sub file 0 (String.length file - 30));
  refused "version 3 is refused" (B.build ~version:3 samples instruments presets);
  refused "a zone pointing past the samples is refused" (B.build samples [ one_inst [ zone 9 ] ] [ one_preset 0 ]);
  refused "a preset zone pointing past the instruments is refused" (B.build samples [ one_inst [ zone 0 ] ] [ one_preset 4 ]);
  refused "an inst table without an instrument is refused"
    (B.build samples [] [ { B.bank = 0; program = 0; p_global = None; p_zones = [] } ]);
  let count id size = snd (B.find_chunk file id) / size in
  refused "the terminal preset's bag must be the last bag"
    (B.patch file "phdr" ~size:38 ~record:(-1) ~off:24 (count "pbag" 4 - 2));
  refused "the terminal instrument's bag must be the last bag"
    (B.patch file "inst" ~size:22 ~record:(-1) ~off:20 (count "ibag" 4));
  refused "the terminal bag's generator must be the terminal generator"
    (B.patch file "pbag" ~size:4 ~record:(-1) ~off:0 (count "pgen" 4));
  refused "and not one before it" (B.patch file "pbag" ~size:4 ~record:(-1) ~off:0 (count "pgen" 4 - 2));
  refused "the terminal bag's modulator must be the terminal modulator"
    (B.patch file "ibag" ~size:4 ~record:(-1) ~off:2 1);
  let with_mod = B.build samples [ one_inst [ B.zone ~mods:[ B.modulator 0 S.gen_pan 10 ] 0 ] ] [ one_preset 0 ] in
  refused "nor one before it" (B.patch with_mod "ibag" ~size:4 ~record:(-1) ~off:2 0);
  refused "preset bags must not go backwards" (B.patch file "phdr" ~size:38 ~record:0 ~off:24 5);
  refused "generator indices must not go backwards" (B.patch file "ibag" ~size:4 ~record:1 ~off:0 0xFFFF)

(* 7.5, 7.9: a key range counts only first, a velocity range only first
   or right after the key range *)
let test_ranges () =
  let sounds b key vel =
    let gm = device_of b in
    on gm ~vel key;
    skip gm 32;
    Midi_gm.sounding gm
  in
  let b = single ~igens:[ keys 60 60 ] () in
  checki "a first key range holds" (sounds b 61 100) 0;
  let b = single ~igens:[ (S.gen_pan, 0); keys 60 60 ] () in
  checki "a key range after another generator is ignored" (sounds b 61 100) 1;
  let b = single ~igens:[ keys 0 127; vels 1 10 ] () in
  checki "a velocity range after the key range holds" (sounds b 60 100) 0;
  let b = single ~igens:[ (S.gen_pan, 0); vels 1 10 ] () in
  checki "a velocity range after another generator is ignored" (sounds b 60 100) 1;
  let b = single ~iglobal:(B.global ~gens:[ keys 60 60 ] ()) () in
  checki "a local zone takes the global key range" (sounds b 61 100) 0;
  checki "and plays inside it" (sounds b 60 100) 1;
  let b = single ~iglobal:(B.global ~gens:[ vels 1 10 ] ()) () in
  checki "a local zone takes the global velocity range" (sounds b 60 100) 0;
  checki "and plays inside that" (sounds b 60 5) 1;
  let b = single ~iglobal:(B.global ~gens:[ keys 60 60 ] ()) ~igens:[ keys 61 61 ] () in
  checki "its own key range wins" (sounds b 61 100) 1;
  let b = single ~pgens:[ keys 70 70 ] () in
  checki "a preset zone's range holds too" (sounds b 60 100) 0

let test_samples () =
  let playable s =
    let b = parse_or_fail (B.build [ sine_sample; s ] [ one_inst [ zone 1 ]; one_inst [ zone 0 ] ] [ one_preset 0 ]) in
    Array.length (S.instruments b).(0).zones = 1
  in
  check "a sample in ROM is dropped" (not (playable (B.sample ~kind:0x8001 sine_points)));
  check "a sample outside smpl is dropped" (not (playable (B.sample ~place:(0, 1_000_000) sine_points)));
  check "a sample ending before it starts is dropped" (not (playable (B.sample ~place:(50, 10) sine_points)));
  check "a sample of rate 0 is dropped" (not (playable (B.sample ~rate:0 sine_points)));
  check "a sample of rate 1 plays" (playable (B.sample ~rate:1 sine_points));
  let b r = single ~sample:(B.sample ~root:r ~loop:(0, sine_period * 200) sine_points) () in
  checki "an unpitched root is 60" (S.samples (b 255)).(0).root 60;
  checki "an illegal root is 60" (S.samples (b 200)).(0).root 60;
  close "and plays the sample's pitch at key 60" (pitch ~b:(b 255) ~prog:0 60) sine_hz ~rel:1e-4;
  let corrected = single ~sample:(B.sample ~correction:(-100) ~loop:(0, sine_period * 200) sine_points) () in
  close "a pitch correction of -100 cents" (pitch ~b:corrected ~prog:0 60) (sine_hz *. Float.pow 2. (-1. /. 12.))
    ~rel:1e-4

let test_presets () =
  let b =
    parse_or_fail
      (B.build samples [ one_inst [ lz 0 ]; one_inst [ lz 2 ] ] [ one_preset 0; one_preset 1 ])
  in
  check "the first of two presets of a number plays" (steady_level ~b 60 > 0.);
  let b =
    parse_or_fail
      (B.build samples [ one_inst [ lz 2 ]; one_inst [ lz 0 ] ]
         [ { B.bank = 0; program = 0; p_global = None; p_zones = [] }; one_preset 1 ])
  in
  check "a preset without zones does not hide the next" (steady_level ~b 60 > 0.)

(* bytes changed at random in a good bank: the parser answers, never
   raises, and whatever it accepts plays without raising *)
let test_fuzz () =
  let st = Random.State.make [| 9 |] in
  let raised = ref 0 in
  for _ = 1 to 1500 do
    let b = Bytes.of_string file in
    for _ = 1 to 1 + Random.State.int st 4 do
      Bytes.set b (Random.State.int st (Bytes.length b)) (Char.chr (Random.State.int st 256))
    done;
    match S.parse (Bytes.to_string b) with
    | Error _ -> ()
    | Ok bk ->
      (match
         let gm = device_of bk in
         for ch = 0 to 15 do
           program gm ~ch (Random.State.int st 10);
           on gm ~ch (Random.State.int st 128)
         done;
         skip gm 64
       with
       | () -> ()
       | exception _ -> incr raised)
    | exception _ -> incr raised
  done;
  checki "changed bytes never raise" !raised 0

let run () =
  test_structure ();
  test_refused ();
  test_ranges ();
  test_samples ();
  test_presets ();
  test_fuzz ()
