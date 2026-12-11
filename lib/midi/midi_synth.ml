(* A MIDI sound module. See midi_synth.mli. *)

type device =
  | Silent
  | General_midi of Midi_sf2.t

(* What a device keeps; one case for each [device]. *)
type engine =
  | Silent_engine
  | Gm of Midi_gm.t

type t = {
  rate : int;
  parser : Midi_parser.t;
  engine : engine;
  mutable left : int;
  mutable right : int;
  mutable mono : int;
  mutable clipped : int;
}

let sample_max = 32767
let sample_min = -32768

let create ~rate device =
  if rate <= 0 then invalid_arg "Midi_synth.create: rate must be positive";
  let engine = match device with Silent -> Silent_engine | General_midi bank -> Gm (Midi_gm.create ~rate bank) in
  { rate; parser = Midi_parser.create (); engine; left = 0; right = 0; mono = 0; clipped = 0 }

let rate t = t.rate
let left t = t.left
let right t = t.right
let mono t = t.mono
let clipped t = t.clipped
let dropped_sysex t = Midi_parser.dropped_sysex t.parser

let deliver t e = match t.engine with Silent_engine -> () | Gm g -> Midi_gm.event g e

let byte t b = Option.iter (deliver t) (Midi_parser.feed t.parser b)

let clip v = if v > sample_max then sample_max else if v < sample_min then sample_min else v

let sample t =
  let l, r =
    match t.engine with
    | Silent_engine -> (0, 0)
    | Gm g ->
      Midi_gm.render g;
      (Midi_gm.left g, Midi_gm.right g)
  in
  let m = l + r in
  t.left <- clip l;
  t.right <- clip r;
  t.mono <- clip m;
  if t.left <> l || t.right <> r || t.mono <> m then t.clipped <- t.clipped + 1
