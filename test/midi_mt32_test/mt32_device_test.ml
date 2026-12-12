(* RFC 0009 stage 5: the MT-32 device (Midi_mt32) and Midi_synth's Mt32:
   the event queue, waiting through a cut, channels, the output stage
   and the rate change, against the parts (Midi_mt32_parts) played by
   hand. *)

open Mt32_fixture
module D = Midi_mt32
module E = Mt32_engine
module Parts = Midi_mt32_parts
module P = Midi_parser
module B = Mt32_timbre_builder

let sysex a data = P.Sysex (Mt32_memory_test.dt1 a data)
let channel_cell = 13
let note ?(channel = 1) ?(velocity = 100) key = P.Note_on { channel; key; velocity }
let release ?(channel = 1) key = P.Note_off { channel; key; velocity = 64 }

(* SysEx that gives parts 0-2 the timbre [s], as Mt32_engine.engine does *)
let timbres ?(s = E.timbre ~plays:1 []) () =
  List.map (fun part -> sysex (address E.timbre_temp (part * Midi_mt32_timbre.size)) (E.codes s)) [ 0; 1; 2 ]

let setup = List.length (timbres ())

let device ?(rate = D.chip_rate) ?(tick = 0) events =
  let d = D.create ~rate ~tick (Lazy.force E.rom) in
  List.iter (D.event d) events;
  d

let out d n =
  Array.init n (fun _ ->
      D.render d;
      (D.left d, D.right d))

let doubled p n =
  Array.init n (fun _ ->
      Parts.next p;
      (2 * Parts.left p, 2 * Parts.right p))

(* One event before each chip sample, the sum doubled; part 0 panned
   so that left and right differ *)
let queue () =
  let n = 400 in
  let d = device (timbres () @ [ P.Control { channel = 1; controller = 10; value = 20 }; note 60; note 64; release 60 ]) in
  let p = E.engine () in
  E.run p setup;
  E.cc p 10 20;
  let pan = doubled p 1 in
  E.on p 60;
  let a = doubled p 1 in
  E.on p 64;
  let b = doubled p 1 in
  E.off p 60;
  let c = doubled p (n - setup - 3) in
  let got = out d n in
  check "silent while the timbres are written" (Array.for_all (( = ) (0, 0)) (Array.sub got 0 setup));
  check "one event a sample, doubled" (Array.sub got setup (n - setup) = Array.concat [ pan; a; b; c ]);
  check "something sounds, left and right apart" (Array.exists (fun (l, r) -> l <> 0 && l <> r) c)

(* Output sample n lies at chip sample n * 32000 / rate, on the line
   between the chip samples around it *)
let chip_rate = 32000

(* Output sample [m] at [rate] from the 32000 Hz samples [chips] *)
let on_line chips rate m =
  let k = m * chip_rate / rate and r = m * chip_rate mod rate in
  let at f =
    if r = 0 then f chips.(k)
    else
      let a = float_of_int (f chips.(k)) and b = float_of_int (f chips.(k + 1)) in
      int_of_float (Float.floor ((((a *. float_of_int (rate - r)) +. (b *. float_of_int r)) /. float_of_int rate) +. 0.5))
  in
  (at fst, at snd)

let rates () =
  let script = timbres () @ [ note 60; note 67 ] in
  let chips = out (device script) 4000 in
  let line = on_line chips in
  List.iter
    (fun rate ->
      let n = 3998 * rate / chip_rate in
      let got = out (device ~rate script) n in
      check (Printf.sprintf "%d Hz" rate) (Array.for_all Fun.id (Array.mapi (fun i v -> v = line rate i) got)))
    (* 128000 meets exact halves, which go up *)
    [ 128000; 64000; 49716; 44100; 22050; 16000 ];
  check "a rate of 0 is refused" (match D.create ~rate:0 ~tick:0 (Lazy.force E.rom) with _ -> false | exception Invalid_argument _ -> true);
  check "a negative tick is refused"
    (match D.create ~rate:49716 ~tick:(-1) (Lazy.force E.rom) with _ -> false | exception Invalid_argument _ -> true)

(* An event given between output samples plays before the next chip
   sample made: the [made]th, where [made] = 1 + ceil ((n - 1) * 32000 /
   rate) after n output samples *)
let later () =
  let rate = 49716 in
  List.iter
    (fun n ->
      let made = if n = 0 then 0 else 1 + (((n - 1) * chip_rate) + rate - 1) / rate in
      let chip = device (timbres ()) and d = device ~rate (timbres ()) in
      let before = out chip made in
      ignore (out d n);
      D.event chip (note 60);
      D.event d (note 60);
      let chips = Array.append before (out chip 4000) in
      let got = out d (3000 - n) in
      check (Printf.sprintf "a note-on after %d samples" n)
        (Array.for_all Fun.id (Array.mapi (fun i v -> v = on_line chips rate (n + i)) got)))
    [ 0; 1; 2; 3; 5; 8; 13 ]

(* Devices made at different ticks keep one grid: the same events
   before the same samples give the same samples *)
let grid () =
  List.iter
    (fun rate ->
      let script = timbres () @ [ note 60; note 67 ] in
      List.iter
        (fun (first, wait) ->
          let early = device ~rate ~tick:first [] and late = device ~rate ~tick:(first + wait) [] in
          ignore (out early wait);
          List.iter (D.event early) script;
          List.iter (D.event late) script;
          check (Printf.sprintf "one grid at %d Hz from %d, %d later" rate first wait) (out early 3000 = out late 3000))
        [ (0, 1); (0, 3); (1000, 3); (1000, 7) ])
    [ 49716; 44100; 32000; 16000 ];
  let d = device ~rate:49716 ~tick:(1 lsl 40) (timbres () @ [ note 60 ]) in
  check "a late tick" (Array.exists (fun (l, _) -> l <> 0) (out d 2000))

let notes_on d part = List.map (fun (k, _, _) -> k) (D.notes d ~part)

(* MIDI channels 2-10 play parts 1-8 and rhythm; a channel may play
   several parts, in part order *)
let channels () =
  let d = device (timbres () @ [ note ~channel:0 50; note ~channel:1 60; note ~channel:2 62 ]) in
  ignore (out d (setup + 3));
  check "channel 1 has no part" (List.for_all (fun part -> D.notes d ~part = []) [ 2; 3; 4; 5; 6; 7; 8 ]);
  check "channels 2 and 3 play parts 1 and 2" (notes_on d 0 = [ 60 ] && notes_on d 1 = [ 62 ]);
  let d = device (timbres () @ [ sysex (address E.system (channel_cell + 1)) [ 1 ]; note 60 ]) in
  ignore (out d (setup + 2));
  check "two parts on one channel" (notes_on d 0 = [ 60 ] && notes_on d 1 = [ 60 ]);
  let d = device (timbres () @ [ sysex (address E.system channel_cell) [ 16 ]; note 60 ]) in
  ignore (out d (setup + 2));
  check "a part switched off" (D.notes d ~part:0 = []);
  let d = device (timbres ~s:(E.timbre ~plays:1 [ (B.tva_time 4, 80) ]) () @ [ note 60; P.Program { channel = 1; program = 5 } ]) in
  ignore (out d (setup + 2));
  check "a program change releases the part's notes"
    (match D.notes d ~part:0 with [ (60, Midi_mt32_voices.Releasing, _) ] -> true | _ -> false);
  let d = device [ sysex 0x200000 [ 1; 2; 3 ]; sysex (address E.patch_temp 0) [ 1 ] ] in
  ignore (out d 2);
  checki "bytes on the display area counted" (D.dropped_bytes d) 3;
  let pressed = device (timbres () @ [ note 60; P.Key_pressure { channel = 1; key = 60; pressure = 127 }; P.Channel_pressure { channel = 1; pressure = 127 } ]) in
  let plain = device (timbres () @ [ note 60; P.Control { channel = 1; controller = 3; value = 0 }; P.Control { channel = 1; controller = 3; value = 0 } ]) in
  check "pressure does nothing" (out pressed 600 = out plain 600)

(* A note-on that must cut a note waits, with every event behind it,
   then plays again from the part that had no room. Parts 0 and 1 are
   both on channel 2 (index 1), part 0 with assign mode 2 so that a
   second 72 would not cut the first; part 2 fills [busy] partials. *)
let crowded ~busy ~second =
  device
    ([
       sysex (address E.patch_temp E.assign_cell) [ 2 ];
       sysex (address E.system E.reserve_cell) [ 1; 2; 0; 0; 0; 0; 0; 0; 0 ];
       sysex (address E.system (channel_cell + 1)) [ 1 ];
     ]
    @ timbres ()
    @ [ sysex (address E.timbre_temp Midi_mt32_timbre.size) (E.codes (E.timbre ~plays:second [])) ]
    @ List.init busy (fun i -> note ~channel:3 (30 + i))
    @ [ note 72; release ~channel:3 40 ])

let crowd_setup busy = 3 + setup + 1 + busy

let waits () =
  let state d key = List.find_map (fun (k, s, _) -> if k = key then Some s else None) (D.notes d ~part:2) in
  (* part 0 takes the last partial; part 1 needs two and cuts twice *)
  let d = crowded ~busy:31 ~second:3 in
  ignore (out d (crowd_setup 31 + 1));
  check "part 0 took the last partial" (notes_on d 0 = [ 72 ]);
  check "part 1 waits for a cut" (notes_on d 1 = [] && state d 30 <> None);
  let k = calls_until ~limit:10_000 (fun () -> ignore (out d 1)) (fun () -> notes_on d 1 <> []) in
  check "the cuts end" (k > 1);
  check "part 1 played it after two cuts" (notes_on d 1 = [ 72 ] && state d 30 = None && state d 31 = None);
  check "part 0 did not hear it again" (notes_on d 0 = [ 72 ]);
  check "the note-off behind it waited" (state d 40 = Some Midi_mt32_voices.Playing);
  ignore (out d 1);
  check "and plays next" (state d 40 = Some Midi_mt32_voices.Releasing);
  (* no room for part 0: it waits, then part 1 cuts in turn *)
  let d = crowded ~busy:32 ~second:1 in
  ignore (out d (crowd_setup 32 + 1));
  check "part 0 waits" (notes_on d 0 = [] && notes_on d 1 = []);
  ignore (calls_until ~limit:10_000 (fun () -> ignore (out d 1)) (fun () -> notes_on d 1 <> []));
  check "then both parts play it" (notes_on d 0 = [ 72 ] && notes_on d 1 = [ 72 ])

(* The queue holds 1023 events, the waiting message among them *)
let limits () =
  let d = device (List.init 1030 (fun i -> P.Control { channel = 1; controller = 3; value = i land 0x7F })) in
  checki "1023 queued, 7 dropped" (D.overflowed d) 7;
  ignore (out d 1);
  D.event d (note 60);
  checki "room for one more" (D.overflowed d) 7;
  D.event d (note 61);
  checki "and no more" (D.overflowed d) 8;
  let d = crowded ~busy:31 ~second:3 in
  ignore (out d (crowd_setup 31 + 1));
  (* the waiting note-on and the note-off behind it leave room for 1021 *)
  List.iter (D.event d) (List.init 1022 (fun _ -> P.Control { channel = 1; controller = 3; value = 0 }));
  checki "a waiting message takes a place" (D.overflowed d) 1

(* Midi_synth with the MT-32: bytes in, the device's samples out,
   clipped once *)
let bytes_of = function
  | P.Sysex s -> (0xF0 :: E.codes s) @ [ 0xF7 ]
  | P.Note_on { channel; key; velocity } -> [ 0x90 + channel; key; velocity ]
  | P.Note_off { channel; key; velocity } -> [ 0x80 + channel; key; velocity ]
  | P.Control { channel; controller; value } -> [ 0xB0 + channel; controller; value ]
  | P.Program { channel; program } -> [ 0xC0 + channel; program ]
  | P.Pitch_bend { channel; value } -> [ 0xE0 + channel; value land 0x7F; value lsr 7 ]
  | P.Key_pressure { channel; key; pressure } -> [ 0xA0 + channel; key; pressure ]
  | P.Channel_pressure { channel; pressure } -> [ 0xD0 + channel; pressure ]

let synth ?(rate = 49716) script =
  let s = Midi_synth.create ~rate ~tick:0 (Midi_synth.Mt32 (Lazy.force E.rom)) in
  List.iter (fun e -> List.iter (Midi_synth.byte s) (bytes_of e)) script;
  s

let sample s =
  Midi_synth.sample s;
  (Midi_synth.left s, Midi_synth.right s, Midi_synth.mono s)

(* FNV-1a over the samples' 16-bit values, kept to 48 bits *)
let digest a =
  let mask = 0xFFFF_FFFF_FFFF in
  Array.fold_left (fun h v -> ((h lxor (v land 0xFFFF)) * 0x100_0000_01b3) land mask) 0x9ce4_8422_2325 a

let script =
  timbres ~s:(E.timbre ~plays:3 []) ()
  @ [
      note 60;
      note ~channel:2 64;
      P.Control { channel = 1; controller = 10; value = 20 };
      P.Pitch_bend { channel = 2; value = 10000 };
      note ~channel:3 ~velocity:60 67;
      release 60;
    ]

let through_synth () =
  let rate = 49716 and n = 3000 in
  let s = synth script and d = device ~rate script in
  let got = Array.init n (fun _ -> sample s) in
  let want = Array.map (fun (l, r) -> (l, r, l + r)) (out d n) in
  check "bytes reach the device" (got = want);
  checki "nothing clipped" (Midi_synth.clipped s) 0;
  let counted = synth ([ sysex 0x200000 [ 1; 2 ] ] @ List.init 1100 (fun _ -> P.Control { channel = 1; controller = 3; value = 0 })) in
  check "the MT-32's counts" (Midi_synth.dropped_bytes counted = 0 && Midi_synth.overflowed counted = 78);
  ignore (sample counted);
  checki "display bytes" (Midi_synth.dropped_bytes counted) 2;
  let flat = Array.concat (Array.to_list (Array.map (fun (l, r, _) -> [| l; r |]) got)) in
  check "something sounds" (Array.exists (( <> ) 0) flat);
  (* The samples of this script, as an arm64 host made them. Synthesis
     is integer arithmetic only (RFC 0009), so an amd64 host must make
     the same: a change here is a change in the sound. *)
  checki "the script's samples" (digest flat) 214320173666028;
  let loud = synth (timbres ~s:(E.timbre ~plays:15 []) () @ List.init 6 (fun i -> note ~velocity:127 (48 + (i * 7)))) in
  let peaks = Array.init 4000 (fun _ -> sample loud) in
  check "a loud chord is clipped" (Midi_synth.clipped loud > 0);
  check "to 16 bits" (Array.for_all (fun (l, r, m) -> List.for_all (fun v -> v >= -32768 && v <= 32767) [ l; r; m ]) peaks)

let run () =
  queue ();
  rates ();
  later ();
  grid ();
  channels ();
  waits ();
  limits ();
  through_synth ()
