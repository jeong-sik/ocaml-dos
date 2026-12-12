(* SoundFont 2 modulators. See midi_sf2_mod.mli; section numbers are the
   SoundFont 2.04 specification's. *)

type source =
  | One                       (* "no controller": its value is 1 *)
  | Velocity
  | Key
  | Key_pressure
  | Channel_pressure
  | Pitch_wheel
  | Wheel_sensitivity
  | Cc of int

type curve = Linear | Concave | Convex | Switch

type mapping = { src : source; curve : curve; bipolar : bool; negative : bool }

type t = {
  primary : mapping;
  secondary : mapping;
  dest : int;
  amount : int;
  absolute : bool;
  ident : int * int * int * int;   (* source, destination, amount source, transform: 9.5's identity *)
}

let dest t = t.dest

(* a source whose value is fixed for the note: no controller, the
   note-on velocity and key *)
let fixed m = match m.src with One | Velocity | Key -> true | Key_pressure | Channel_pressure | Pitch_wheel | Wheel_sensitivity | Cc _ -> false

let varies t = not (fixed t.primary && fixed t.secondary)

(* 8.2: bits 0-6 index, 7 CC, 8 D, 9 P, 10-15 type *)
let index_mask = 0x7F
let cc_bit = 0x80
let direction_bit = 0x100
let polarity_bit = 0x200
let type_shift = 10
let link_index = 127
let link_dest_bit = 0x8000

let general_source = function
  | 0 -> Some One
  | 2 -> Some Velocity
  | 3 -> Some Key
  | 10 -> Some Key_pressure
  | 13 -> Some Channel_pressure
  | 14 -> Some Pitch_wheel
  | 16 -> Some Wheel_sensitivity
  | _ -> None (* reserved, or 127: a link, which this synthesizer does not chain *)

(* 8.2.1: MIDI functions, and 33-63, the low halves of 1-31 *)
let illegal_cc i = i = 0 || i = 6 || (i >= 32 && i <= 63) || (i >= 98 && i <= 101) || i >= 120

let mapping_of e =
  let i = e land index_mask in
  let src =
    if e land cc_bit <> 0 then if illegal_cc i then None else Some (Cc i) else general_source i
  in
  let curve =
    match e lsr type_shift with 0 -> Some Linear | 1 -> Some Concave | 2 -> Some Convex | 3 -> Some Switch | _ -> None
  in
  match (src, curve) with
  | Some src, Some curve ->
    Some { src; curve; bipolar = e land polarity_bit <> 0; negative = e land direction_bit <> 0 }
  | _ -> None

let linear_transform = 0
let absolute_transform = 2

let make ~source ~dest ~amount ~amount_source ~transform =
  match (mapping_of source, mapping_of amount_source) with
  | Some primary, Some secondary
    when dest land link_dest_bit = 0 && dest < Midi_sf2.gen_count
         && (transform = linear_transform || transform = absolute_transform) ->
    Some
      { primary; secondary; dest; amount; absolute = transform = absolute_transform;
        ident = (source, dest, amount_source, transform) }
  | _ -> None

let of_file (m : Midi_sf2.modulator) =
  if m.source land index_mask = link_index && m.source land cc_bit = 0 then None
  else
    make ~source:m.source ~dest:m.dest ~amount:m.amount ~amount_source:m.amount_source
      ~transform:m.transform

(* 8.4.1-8.4.7, with 8.4.5's source and 8.4.6's destination as the text
   reads them *)
let default_specs =
  [ (0x0502, Midi_sf2.gen_attenuation, 960);            (* velocity, concave, negative *)
    (0x0102, Midi_sf2.gen_filter_fc, -2400);            (* velocity, linear, negative *)
    (0x000D, Midi_sf2.gen_vib_lfo_to_pitch, 50);        (* channel pressure *)
    (0x0081, Midi_sf2.gen_vib_lfo_to_pitch, 50);        (* CC1 *)
    (0x0587, Midi_sf2.gen_attenuation, 960);            (* CC7, concave, negative *)
    (0x028A, Midi_sf2.gen_pan, 1000);                   (* CC10, linear, bipolar *)
    (0x058B, Midi_sf2.gen_attenuation, 960) ]           (* CC11, concave, negative *)

let defaults =
  List.filter_map
    (fun (source, dest, amount) -> make ~source ~dest ~amount ~amount_source:0 ~transform:linear_transform)
    default_specs

(* [base] with [more] laid over it, in linear time: a modulator identical
   to one already there is joined to it by [join] and keeps its place;
   any other comes after, in order. *)
let lay ~join base more =
  let at = Hashtbl.create 16 and order = ref [] in
  let put m =
    match Hashtbl.find_opt at m.ident with
    | Some x -> Hashtbl.replace at m.ident (join x m)
    | None ->
      Hashtbl.add at m.ident m;
      order := m.ident :: !order
  in
  List.iter put base;
  List.iter put more;
  List.rev_map (fun id -> Hashtbl.find at id) !order

(* the later of two identical modulators replaces the earlier *)
let supersede base more = lay ~join:(fun _ m -> m) base more
let add_to base more = lay ~join:(fun x m -> { x with amount = x.amount + m.amount }) base more

let read l = List.filter_map of_file l

let instrument_list ~global ~local = supersede (supersede defaults (read global)) (read local)

let preset_list inst ~global ~local = add_to inst (supersede [] (supersede (read global) (read local)))

(* ---------- values ---------- *)

let q16 = Midi_tables.q16
let top = 127
let half = 64
let wheel_centre = 8192
let wheel_top = 16383
let cents_per_semitone = 100

(* A 0-127 value on its curve, in Q16 *)
let unipolar curve v =
  match curve with
  | Linear -> v * (q16 / 128)                       (* 127 is 127/128, 8.2.4 *)
  | Concave -> Midi_tables.concave_q16 v
  | Convex -> Midi_tables.convex_q16 v
  | Switch -> if v >= half then q16 else 0

(* Bipolar: the lower half of the range runs the curve down from the
   middle, the upper half up, so a linear curve is 2x - 1. *)
let bipolar curve v =
  match curve with
  | Linear -> (v - half) * (2 * q16 / 128)
  | Switch -> if v >= half then q16 else -q16
  | Concave | Convex ->
    let d = v - half in
    if d >= 0 then unipolar curve (min top (2 * d)) else -unipolar curve (min top (-2 * d))

let seven m v =
  let v = if m.negative then top - v else v in
  if m.bipolar then bipolar m.curve v else unipolar m.curve v

let map m ~velocity ~key ch =
  match m.src with
  | One -> q16
  | Velocity -> seven m velocity
  | Key -> seven m key
  | Key_pressure -> seven m (Midi_channel.key_pressure ch ~key)
  | Channel_pressure -> seven m (Midi_channel.pressure ch)
  | Cc i -> seven m (Midi_channel.controller ch i)
  | Pitch_wheel ->
    let w = Midi_channel.bend ch in
    let w = if m.negative then wheel_top - w else w in
    (match m.curve with
     | Linear -> if m.bipolar then (w - wheel_centre) * (q16 / wheel_centre) else w * (q16 / (2 * wheel_centre))
     | Concave | Convex | Switch ->
       (* the curves are tables over seven bits *)
       let m7 = { m with negative = false } in
       seven m7 (w lsr 7))
  | Wheel_sensitivity ->
    (* semitones over 128, unipolar (8.4.10) *)
    let v = Midi_channel.bend_range_cents ch * q16 / (cents_per_semitone * 128) in
    if m.negative then q16 - v else v

(* amount x primary x secondary, the two in Q16: 2^15 x 2^16 x 2^16 fits,
   and 2^32 of it is one unit, so 2^24 is 1/256. *)
let product_to_q8 = 24

let value_q8 t ~velocity ~key ch =
  let a = map t.primary ~velocity ~key ch and b = map t.secondary ~velocity ~key ch in
  let v = (t.amount * a * b) asr product_to_q8 in
  if t.absolute then abs v else v
