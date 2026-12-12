(* RFC 0009 stage 3: notes, channels and voices of the General MIDI
   device; modulators one by one; a bank at the ends of every range and
   one built to make a note slow; the same bytes making the same samples. *)

open Gm_fixture

(* ---------- notes, channels, voices ---------- *)

let sign_of ?(ch = 0) ?(vel = 127) ?(setup = fun _ -> ()) key =
  let gm = device () in
  setup gm;
  on gm ~ch ~vel key;
  skip gm (seconds 0.02);
  compare (last (mono (render gm 1))) 0

let test_channels () =
  checki "channel 10 plays bank 128" (sign_of ~ch:9 36) (-1);
  checki "channel 10 falls back to bank 128 program 0" (sign_of ~ch:9 ~setup:(fun gm -> program gm ~ch:9 40) 36) (-1);
  checki "a missing bank falls back to bank 0" (sign_of ~setup:(fun gm -> cc gm 0 3; program gm 0) 60) 1;
  (* CC0 = 8 takes effect at the program change: bank 8 program 1 is
     the constant, bank 0 program 1 the sine *)
  let gm = device () in
  cc gm 0 8;
  program gm 1;
  on gm 60;
  skip gm (seconds 0.02);
  let a = mono (render gm 200) in
  check "CC0 picks the bank" (Array.for_all (fun v -> v = a.(0)) a && a.(0) > 0);
  checki "key 59 plays the low zone" (sign_of ~setup:(fun gm -> program gm 7) 59) 1;
  checki "key 60 plays the high zone" (sign_of ~setup:(fun gm -> program gm 7) 60) (-1);
  checki "velocity 63 plays the soft zone" (sign_of ~vel:63 ~setup:(fun gm -> program gm 8) 60) 1;
  checki "velocity 64 plays the loud zone" (sign_of ~vel:64 ~setup:(fun gm -> program gm 8) 60) (-1)

let test_voices () =
  let gm = device () in
  on gm 60;
  on gm 60;
  skip gm 4;
  checki "the same key again: two voices while the first releases" (Midi_gm.sounding gm) 2;
  skip gm (seconds 0.01);
  checki "then one" (Midi_gm.sounding gm) 1;
  (* exclusive class 1: key 42 cuts key 46 within about a millisecond *)
  let gm = device () in
  on gm ~ch:9 46;
  on gm ~ch:9 36;
  skip gm (seconds 0.01);
  on gm ~ch:9 42;
  skip gm (seconds 0.005);
  checki "an exclusive class cuts the other note, not key 36" (Midi_gm.sounding gm) 2;
  (* the sustain pedal *)
  let gm = device () in
  cc gm 64 127;
  on gm 60;
  skip gm (seconds 0.01);
  off gm 60;
  skip gm (seconds 0.1);
  checki "a note held by the pedal sounds on" (Midi_gm.sounding gm) 1;
  close "at its level" (now gm) settled ~rel:5e-3;
  cc gm 64 0;
  skip gm (seconds 0.01);
  checki "the pedal up releases it" (Midi_gm.sounding gm) 0;
  (* all notes off releases, all sound off cuts *)
  let gm = device () in
  on gm 60;
  on gm 64;
  skip gm 32;
  cc gm 123 0;
  checki "all notes off leaves the releases sounding" (Midi_gm.sounding gm) 2;
  skip gm (seconds 0.01);
  checki "then they end" (Midi_gm.sounding gm) 0;
  let gm = device () in
  on gm 60;
  skip gm 32;
  cc gm 120 0;
  checki "all sound off is at once" (Midi_gm.sounding gm) 0;
  (* more notes than voices *)
  let gm = device () in
  for k = 0 to Midi_gm.voices + 9 do
    on gm (k mod 128)
  done;
  skip gm 32;
  checki "never more than the voices" (Midi_gm.sounding gm) Midi_gm.voices;
  (* GM System On, F0 7E dev 09 01 F7: power-on and silence *)
  let gm = device () in
  cc gm 7 0;
  on gm 60;
  skip gm 32;
  ev gm (P.Sysex "\x7E\x7F\x09\x01");
  checki "GM System On silences" (Midi_gm.sounding gm) 0;
  on gm 60;
  skip gm (seconds 0.05);
  close "and resets CC7" (now gm) settled ~rel:5e-3;
  (* the channel mode messages release the channel's notes *)
  List.iter
    (fun n ->
      let gm = device () in
      on gm 60;
      on gm ~ch:1 60;
      skip gm 32;
      cc gm n 0;
      skip gm (seconds 0.01);
      checki (Printf.sprintf "CC%d releases the channel's notes, not the others" n) (Midi_gm.sounding gm) 1)
    [ 124; 125; 126; 127 ]

(* A note that finds no free voice takes the quietest released one, else
   the oldest. The notes release over a second. *)
let test_stealing () =
  let long = single ~sample:(looped (constant level 2000)) ~igens:[ (vol + 5, one_second) ] () in
  let fill gm =
    for k = 0 to Midi_gm.voices - 1 do
      on gm k
    done
  in
  let gm = device_of long in
  fill gm;
  skip gm 32;
  on gm 100;
  check "with none released the oldest goes" (not (List.mem (0, 0) (Midi_gm.playing gm)));
  check "and the newest stays" (List.mem (0, 63) (Midi_gm.playing gm));
  let gm = device_of long in
  fill gm;
  (* past the 1 ms delay and attack: a note off in the delay ends the note
     at once *)
  skip gm (seconds 0.01);
  off gm 20;
  skip gm (seconds 0.2);
  off gm 30;
  skip gm (seconds 0.01);
  on gm 100;
  let p = Midi_gm.playing gm in
  check "the quietest released note goes" (not (List.mem (0, 20) p));
  check "not a louder released one" (List.mem (0, 30) p);
  check "nor the oldest sounding one" (List.mem (0, 0) p);
  checki "all voices still sound" (List.length p) Midi_gm.voices


(* ---------- modulators ---------- *)

let test_modulators () =
  let module M = Midi_sf2_mod in
  let m ?(amount_source = 0) ?(transform = 0) source dest amount = { S.source; dest; amount; amount_source; transform } in
  let cc7 = 0x0587 in
  checki "seven defaults" (List.length M.defaults) 7;
  let ch = Midi_channel.create () in
  Midi_channel.control ch 7 0;
  let on_atten l = List.filter (fun x -> M.dest x = S.gen_attenuation) l in
  let total l = List.fold_left (fun a x -> a + M.value_q8 x ~velocity:127 ~key:60 ch) 0 (on_atten l) in
  (* CC7 at 0 is the curve's end: all of 960 cB *)
  checki "CC7 at 0 is 960 cB" (total M.defaults) (960 * 256);
  let silenced = M.instrument_list ~global:[ m cc7 S.gen_attenuation 0 ] ~local:[] in
  checki "an identical instrument modulator replaces the default" (List.length silenced) 7;
  checki "so CC7 does nothing" (total silenced) 0;
  let local_wins = M.instrument_list ~global:[ m cc7 S.gen_attenuation 0 ] ~local:[ m cc7 S.gen_attenuation 480 ] in
  checki "the local zone's replaces the global zone's" (total local_wins) (480 * 256);
  let added = M.preset_list M.defaults ~global:[] ~local:[ m cc7 S.gen_attenuation 480 ] in
  checki "a preset modulator adds to the instrument's" (total added) (1440 * 256);
  let other = M.preset_list M.defaults ~global:[] ~local:[ m 0x0587 S.gen_pan 100 ] in
  checki "one with another destination joins" (List.length other) 8;
  let dropped what x = check what (M.of_file x = None) in
  dropped "a link source is dropped" (m 127 S.gen_attenuation 10);
  dropped "a link destination is dropped" (m cc7 0x8001 10);
  dropped "CC6, data entry, is dropped" (m 0x0086 S.gen_attenuation 10);
  dropped "CC33, a low half, is dropped" (m 0x00A1 S.gen_attenuation 10);
  dropped "an unknown transform is dropped" (m ~transform:1 cc7 S.gen_attenuation 10);
  dropped "a destination past the generators is dropped" (m cc7 61 10);
  (* bipolar linear CC10 to pan, 8.4.6: -1 at 0, 0 at 64 *)
  let pan = List.find (fun x -> M.dest x = S.gen_pan) M.defaults in
  Midi_channel.control ch 10 0;
  checki "CC10 at 0 is pan -1000" (M.value_q8 pan ~velocity:127 ~key:60 ch) (-1000 * 256);
  Midi_channel.control ch 10 64;
  checki "CC10 at 64 is the middle" (M.value_q8 pan ~velocity:127 ~key:60 ch) 0;
  (* an absolute-value transform turns the negative half up *)
  let abs_pan = Option.get (M.of_file (m ~transform:2 0x028A S.gen_pan 1000)) in
  Midi_channel.control ch 10 0;
  checki "absolute value" (M.value_q8 abs_pan ~velocity:127 ~key:60 ch) (1000 * 256);
  let value src v ~key =
    Midi_channel.control ch 16 v;
    M.value_q8 (Option.get (M.of_file (m src S.gen_pan 1000))) ~velocity:127 ~key ch
  in
  (* CC16, switch (type 3): 0 below 64, 1 from 64 *)
  let switch = (3 lsl 10) lor 0x90 in
  checki "a switch is off at 63" (value switch 63 ~key:60) 0;
  checki "and on at 64" (value switch 64 ~key:60) (1000 * 256);
  (* the key number, linear: key / 128 *)
  checki "the key as a source" (value 3 0 ~key:64) (500 * 256);
  checki "another key" (value 3 0 ~key:32) (250 * 256);
  (* CC16 concave and bipolar (type 1, P): the curve down from the middle
     to -1 at 0, up to concave (126) = 0.877 at 127 *)
  let concave_bipolar = (1 lsl 10) lor 0x200 lor 0x90 in
  checki "concave bipolar is -1 at 0" (value concave_bipolar 0 ~key:60) (-1000 * 256);
  check "and near +0.88 at 127" (abs (value concave_bipolar 127 ~key:60 - (877 * 256)) < 256);
  checki "and 0 in the middle" (value concave_bipolar 64 ~key:60) 0;
  (* many identical modulators in one zone come to one *)
  let many = List.init 20000 (fun i -> m 0x0587 S.gen_attenuation i) in
  checki "identical modulators in one zone come to one" (List.length (M.instrument_list ~global:many ~local:many)) 7



(* ---------- a bank at the ends of every range ---------- *)

(* Every generator a zone may hold at its largest or smallest 16-bit
   value, in the instrument and again in the preset, with modulators of
   many sources at full amount: the device must neither raise nor stop
   (8.1.3 asks for the nearest legal value). With the sample offsets in,
   the voices may be silent; without them they must sound. *)
let test_extremes () =
  let offsets =
    [ S.gen_start_offset; S.gen_end_offset; S.gen_loop_start_offset; S.gen_loop_end_offset; S.gen_start_coarse;
      S.gen_end_coarse; S.gen_loop_start_coarse; S.gen_loop_end_coarse ]
  in
  let structural g = g = S.gen_instrument || g = S.gen_sample_id || g = S.gen_key_range || g = S.gen_vel_range in
  let sources = [ 0; 2; 3; 10; 13; 14; 16; 0x81; 0x87; 0x8A; 0x8B; 0x0502; 0x0D02; 0x0E81 ] in
  let dests = [ 8; 9; 10; 11; 13; 17; 48; 51; 52 ] in
  List.iter
    (fun (v, with_offsets) ->
      let gens =
        List.filter_map
          (fun g -> if structural g || ((not with_offsets) && List.mem g offsets) then None else Some (g, v))
          (List.init S.gen_count Fun.id)
      in
      let mods = List.concat_map (fun src -> List.map (fun d -> B.modulator src d v) dests) sources in
      let file =
        B.build samples
          [ { B.i_global = None; i_zones = [ zone ~gens ~mods 1 ] } ]
          [ { B.bank = 0; program = 0; p_global = None; p_zones = [ zone ~gens ~mods 0 ] } ]
      in
      match S.parse file with
      | Error e -> check ("the extreme bank parses: " ^ e) false
      | Ok b ->
        let gm = Midi_gm.create ~rate b in
        let name = Printf.sprintf "generators at %d%s" v (if with_offsets then " with offsets" else "") in
        match
          for k = 0 to 127 do
            on gm k ~vel:(1 + (k mod 127))
          done;
          if not with_offsets then check (name ^ ": voices sound") (Midi_gm.sounding gm > 0);
          for c = 0 to 127 do
            cc gm (c land 0x1F) c
          done;
          bend gm 16383;
          ev gm (P.Channel_pressure { channel = 0; pressure = 127 });
          skip gm (seconds 0.05);
          for k = 0 to 127 do
            off gm k
          done;
          skip gm (seconds 0.05)
        with
        | () -> ()
        | exception e -> check (name ^ ": " ^ Printexc.to_string e) false)
    [ (32767, false); (-32768, false); (32767, true); (-32768, true) ]

(* A preset of 300 zones, each playing an instrument of 300 zones that
   all hold the note: 90000 pairs. The note opens 64 voices; it looks at
   no more than Midi_gm.pairs_per_note pairs. *)
let test_crowded () =
  let k = 300 in
  let file =
    B.build samples
      [ { B.i_global = None; i_zones = List.init k (fun _ -> zone ~gens:[ loop_mode ] 0) } ]
      [ { B.bank = 0; program = 0; p_global = None; p_zones = List.init k (fun _ -> zone 0) } ]
  in
  let gm = device_of (parse_or_fail file) in
  on gm 60;
  checki "a crowded preset opens every voice" (Midi_gm.sounding gm) Midi_gm.voices;
  (* the first 64 zones play a positive sample, 36 more a negative one: a
     note that started them all would end with fewer positive voices *)
  let file =
    B.build
      [ looped (constant level 2000); looped (constant (-2 * level) 2000) ]
      [ { B.i_global = None;
          i_zones = List.init 100 (fun i -> zone ~gens:[ loop_mode ] (if i < Midi_gm.voices then 0 else 1)) } ]
      [ { B.bank = 0; program = 0; p_global = None; p_zones = [ zone 0 ] } ]
  in
  let gm = device_of (parse_or_fail file) in
  on gm 60;
  skip gm (seconds 0.02);
  close "a note starts the first 64 pairs in file order" (now gm) (Float.of_int Midi_gm.voices *. settled) ~rel:5e-3;
  (* [n] preset zones of an instrument of 256 zones that do not play key
     60, then one zone of an instrument that does: 256 of them make
     65536 pairs, and the note stops looking before the last *)
  let late n =
    let file =
      B.build samples
        [ { B.i_global = None; i_zones = List.init 256 (fun _ -> zone ~gens:[ keys 0 0 ] 0) };
          { B.i_global = None; i_zones = [ zone ~gens:[ loop_mode ] 0 ] } ]
        [ { B.bank = 0; program = 0; p_global = None; p_zones = List.init n (fun _ -> zone 0) @ [ zone 1 ] } ]
    in
    let gm = device_of (parse_or_fail file) in
    on gm 60;
    Midi_gm.sounding gm
  in
  checki "a zone pair past 65280 still plays" (late 255) 1;
  checki "a note looks at no more than 65536 pairs" (late (Midi_gm.pairs_per_note / 256)) 0

(* ---------- through the bytes, and the same every time ---------- *)

let script =
  (* time in samples, bytes *)
  [ (0, [ 0xC0; 4; 0xC1; 3; 0xB0; 1; 64 ]);
    (0, [ 0x90; 72; 127; 0x91; 60; 100; 0xB1; 10; 30 ]);
    (2000, [ 0x99; 36; 110; 46; 90 ]);
    (4000, [ 0xE0; 0; 0x50; 0x99; 42; 100 ]);
    (12000, [ 0x80; 72; 0; 0xB0; 64; 127; 0x90; 67; 90 ]);
    (20000, [ 0x81; 60; 0; 0x80; 67; 0; 0xB0; 64; 0 ]) ]

let run_script () =
  let s = Midi_synth.create ~rate ~tick:0 (Midi_synth.General_midi bank) in
  let out = Array.make (2 * seconds 0.6) 0 in
  let todo = ref script in
  for i = 0 to (Array.length out / 2) - 1 do
    let rec due () =
      match !todo with
      | (t, bytes) :: rest when t <= i ->
        List.iter (Midi_synth.byte s) bytes;
        todo := rest;
        due ()
      | _ :: _ | [] -> ()
    in
    due ();
    Midi_synth.sample s;
    out.(2 * i) <- Midi_synth.left s;
    out.((2 * i) + 1) <- Midi_synth.right s
  done;
  out

(* FNV-1a over the samples' 16-bit values, kept to 48 bits *)
let digest a =
  let mask = 0xFFFF_FFFF_FFFF in
  Array.fold_left (fun h v -> ((h lxor (v land 0xFFFF)) * 0x100_0000_01b3) land mask) 0x9ce4_8422_2325 a

let test_bytes () =
  let a = run_script () and b = run_script () in
  check "the same bytes make the same samples" (a = b);
  check "something sounds" (Array.exists (fun v -> v <> 0) a);
  let d = digest a in
  (* The samples of this script, as an arm64 host made them. Synthesis
     is integer arithmetic only (RFC 0009), so an amd64 host must make
     the same: a change here is a change in the sound. *)
  checki "the script's samples" d 179748677935303;
  let s = Midi_synth.create ~rate ~tick:0 (Midi_synth.General_midi bank) in
  List.iter (Midi_synth.byte s) [ 0xC0; 1; 0x90; 60; 127 ];
  let a = Array.init (seconds 0.3) (fun _ -> Midi_synth.sample s; Midi_synth.left s + Midi_synth.right s) in
  close "bytes reach the device" (frequency (Array.sub a (seconds 0.02) (seconds 0.25))) sine_hz ~rel:1e-4;
  check "a rate of 0 is refused" (match Midi_gm.create ~rate:0 bank with exception Invalid_argument _ -> true | _ -> false)

let run () =
  test_channels ();
  test_voices ();
  test_stealing ();
  test_modulators ();
  test_extremes ();
  test_crowded ();
  test_bytes ()


