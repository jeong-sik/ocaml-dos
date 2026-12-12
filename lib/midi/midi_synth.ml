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
  mutable clipped : int;
}

let sample_max = 32767
let sample_min = -32768

let kind = function
  | Silent -> None
  | General_midi _ -> Some Midi_settings.General_midi
  | Mt32 rom -> Some (Midi_settings.Mt32 (Midi_mt32_rom.profile rom))

let another_kind () = invalid_arg "Midi_synth.create: the settings are of another device"

let create ~rate ~tick ?settings device =
  if rate <= 0 then invalid_arg "Midi_synth.create: rate must be positive";
  if tick < 0 then invalid_arg "Midi_synth.create: tick must not be negative";
  let parser = match settings with Some s -> Midi_settings.parser s | None -> Midi_parser.create () in
  let held = Option.map Midi_settings.device settings in
  let engine =
    match (device, held) with
    | Silent, _ -> Silent_engine
    | General_midi bank, None -> Gm (Midi_gm.create ~rate bank)
    | General_midi bank, Some (Gm s) -> Gm (Midi_gm.create ~rate ~settings:s bank)
    | Mt32 rom, None -> La (Midi_mt32.create ~rate ~tick rom)
    | Mt32 rom, Some (La s) ->
      if not (Midi_mt32_profile.equal (Midi_mt32_rom.profile rom) (Midi_mt32_memory.profile (Midi_mt32_settings.memory s)))
      then another_kind ();
      La (Midi_mt32.create ~rate ~tick ~settings:s rom)
    | General_midi _, Some (La _) | Mt32 _, Some (Gm _) -> another_kind ()
  in
  { rate; parser; engine; left = 0; right = 0; clipped = 0 }

let settings t =
  let copy device = Some (Midi_settings.copy (Midi_settings.assemble t.parser device)) in
  match t.engine with
  | Silent_engine -> None
  | Gm g -> copy (Gm (Midi_gm.settings g))
  | La m -> copy (La (Midi_mt32.settings m))

let rate t = t.rate
let left t = t.left
let right t = t.right
let clipped t = t.clipped
type dropped = { sysex : int; data_bytes : int; queue_full : int }

let dropped t =
  let data_bytes, queue_full =
    match t.engine with
    | Silent_engine | Gm _ -> (0, 0)
    | La m -> (Midi_mt32.dropped_bytes m, Midi_mt32.overflowed m)
  in
  { sysex = Midi_parser.dropped_sysex t.parser; data_bytes; queue_full }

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
  t.left <- clip l;
  t.right <- clip r;
  if t.left <> l || t.right <> r then t.clipped <- t.clipped + 1
