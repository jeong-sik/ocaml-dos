(* A MIDI sound module. See midi_synth.mli. *)

type device =
  | Silent
  | General_midi of Midi_sf2.t
  | Mt32 of Midi_mt32_rom.t

(* What a device keeps; one case for each [device]. *)
type engine =
  | Silent_engine
  | Gm of Midi_gm.t
  | La of Midi_mt32.t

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

let create ~rate ~tick device =
  if rate <= 0 then invalid_arg "Midi_synth.create: rate must be positive";
  if tick < 0 then invalid_arg "Midi_synth.create: tick must not be negative";
  let engine =
    match device with
    | Silent -> Silent_engine
    | General_midi bank -> Gm (Midi_gm.create ~rate bank)
    | Mt32 rom -> La (Midi_mt32.create ~rate ~tick rom)
  in
  { rate; parser = Midi_parser.create (); engine; left = 0; right = 0; mono = 0; clipped = 0 }

let rate t = t.rate
let left t = t.left
let right t = t.right
let mono t = t.mono
let clipped t = t.clipped
let dropped_sysex t = Midi_parser.dropped_sysex t.parser
let dropped_bytes t = match t.engine with Silent_engine | Gm _ -> 0 | La m -> Midi_mt32.dropped_bytes m
let overflowed t = match t.engine with Silent_engine | Gm _ -> 0 | La m -> Midi_mt32.overflowed m

let deliver t e = match t.engine with Silent_engine -> () | Gm g -> Midi_gm.event g e | La m -> Midi_mt32.event m e

let byte t b = Option.iter (deliver t) (Midi_parser.feed t.parser b)

let clip v = if v > sample_max then sample_max else if v < sample_min then sample_min else v

let sample t =
  let l, r =
    match t.engine with
    | Silent_engine -> (0, 0)
    | Gm g ->
      Midi_gm.render g;
      (Midi_gm.left g, Midi_gm.right g)
    | La m ->
      Midi_mt32.render m;
      (Midi_mt32.left m, Midi_mt32.right m)
  in
  let m = l + r in
  t.left <- clip l;
  t.right <- clip r;
  t.mono <- clip m;
  if t.left <> l || t.right <> r || t.mono <> m then t.clipped <- t.clipped + 1
