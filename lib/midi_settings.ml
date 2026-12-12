(* What a machine's MIDI bytes leave behind. See midi_settings.mli. *)

module Io = Midi_state_io

type kind = General_midi | Mt32 of Midi_mt32_profile.t
type device = Gm of Midi_gm_settings.t | La of Midi_mt32_settings.t
type t = { parser : Midi_parser.t; device : device }

let create kind =
  let device =
    match kind with
    | General_midi -> Gm (Midi_gm_settings.create ())
    | Mt32 profile -> La (Midi_mt32_settings.create profile)
  in
  { parser = Midi_parser.create (); device }

let assemble parser device = { parser; device }
let parser t = t.parser
let device t = t.device

let kind t =
  match t.device with
  | Gm _ -> General_midi
  | La s -> Mt32 (Midi_mt32_memory.profile (Midi_mt32_settings.memory s))

let equal_kind a b =
  match (a, b) with
  | General_midi, General_midi -> true
  | Mt32 p, Mt32 q -> Midi_mt32_profile.equal p q
  | General_midi, Mt32 _ | Mt32 _, General_midi -> false

let apply t e =
  match t.device with
  | Gm s -> ignore (Midi_gm_settings.event s e)
  | La s -> Midi_mt32_settings.event s e

let byte t b = Option.iter (apply t) (Midi_parser.feed t.parser b)

let copy t =
  let device =
    match t.device with
    | Gm s -> Gm (Midi_gm_settings.copy s)
    | La s -> La (Midi_mt32_settings.copy s)
  in
  { parser = Midi_parser.copy t.parser; device }

(* device tags *)
let gm_tag = 0
let mt32_tag = 1

let save (o : Io.sink) t =
  Midi_parser.save o t.parser;
  match t.device with
  | Gm s ->
    o.put_byte ~what:"MIDI device" ~lo:gm_tag ~hi:mt32_tag gm_tag;
    Midi_gm_settings.save o s
  | La s ->
    o.put_byte ~what:"MIDI device" ~lo:gm_tag ~hi:mt32_tag mt32_tag;
    Midi_mt32_settings.save o s

let load (i : Io.source) =
  let parser = Midi_parser.load i in
  let tag = i.get_byte ~what:"MIDI device" ~lo:gm_tag ~hi:mt32_tag in
  let device = if tag = gm_tag then Gm (Midi_gm_settings.load i) else La (Midi_mt32_settings.load i) in
  { parser; device }
