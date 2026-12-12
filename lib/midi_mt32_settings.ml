(* What MIDI messages leave behind in an MT-32. See
   midi_mt32_settings.mli. *)

module Mem = Midi_mt32_memory

type controls = { mutable volume : int; mutable expression : int; mutable modulation : int; mutable bend : int }
type system = { mutable master_volume : int; mutable master_tune : int }

type action =
  | Release_held of int
  | Notes_off of { part : int; pedal : bool }
  | Sound_off of int
  | Stop_all

type part = {
  controls : controls;
  mutable pedal : bool;
  mutable rpn : int;  (* the chosen RPN, MSB and LSB *)
  mutable nrpn : bool;
}

type t = { memory : Mem.t; parts : part array; system : system }

(* Part.cpp:63-75, 151-155. Munt leaves the NRPN flag unset at power-on;
   here it starts clear. *)
let no_rpn = 0xFFFF
let full_expression = 100

let fresh () =
  { controls = { volume = 0; expression = full_expression; modulation = 0; bend = 0 }; pedal = false; rpn = no_rpn; nrpn = false }

(* The notes read these from here; the device reads them from memory, so
   every write to memory is followed by this. *)
let sync t =
  t.system.master_volume <- Mem.master_volume t.memory;
  t.system.master_tune <- Mem.master_tune t.memory;
  Array.iteri (fun p part -> part.controls.volume <- (Mem.patch t.memory ~part:p).level) t.parts

let create profile =
  let t =
    {
      memory = Mem.create profile;
      parts = Array.init Mem.part_count (fun _ -> fresh ());
      system = { master_volume = 0; master_tune = 0 };
    }
  in
  sync t;
  t

let copy_part p =
  let c = p.controls in
  {
    p with
    controls = { volume = c.volume; expression = c.expression; modulation = c.modulation; bend = c.bend };
  }

let copy t =
  {
    memory = Mem.copy t.memory;
    parts = Array.map copy_part t.parts;
    system = { master_volume = t.system.master_volume; master_tune = t.system.master_tune };
  }

let memory t = t.memory
let controls t ~part = t.parts.(part).controls
let system t = t.system
let pedal t ~part = t.parts.(part).pedal

(* Part.cpp:118-130 *)
let set_pedal t p pressed =
  let part = t.parts.(p) in
  if part.pedal && not pressed then begin
    part.pedal <- false;
    [ Release_held p ]
  end
  else begin
    part.pedal <- pressed;
    []
  end

(* Part.cpp:144-150 *)
let reset_controllers t p =
  let c = t.parts.(p).controls in
  c.modulation <- 0;
  c.expression <- full_expression;
  c.bend <- 0;
  set_pedal t p false

type controller =
  | Modulation
  | Data_entry
  | Volume
  | Pan
  | Expression
  | Hold
  | Nrpn
  | Rpn_lsb
  | Rpn_msb
  | Reset_controllers
  | All_notes_off
  | Mode

(* Synth.cpp:1241-1300 *)
let controller = function
  | 1 -> Some Modulation
  | 6 -> Some Data_entry
  | 7 -> Some Volume
  | 10 -> Some Pan
  | 11 -> Some Expression
  | 64 -> Some Hold
  | 98 | 99 -> Some Nrpn
  | 100 -> Some Rpn_lsb
  | 101 -> Some Rpn_msb
  | 121 -> Some Reset_controllers
  | 123 -> Some All_notes_off
  | 124 | 125 | 126 | 127 -> Some Mode
  | _ -> None

(* Part.cpp:89-117, 327-378 *)
let bender_rpn = 0
let max_bender_range = 24
let midi_top = 127
let percent = 100
let pan_numerator = 8
let pan_denominator = 68
let pedal_down = 64
let byte_bits = 8
let low_byte = 0xFF

let control t ~part ~controller:number ~value =
  let p = t.parts.(part) in
  match controller number with
  | None -> []
  | Some Modulation ->
    p.controls.modulation <- value;
    []
  | Some Data_entry ->
    if (not p.nrpn) && p.rpn = bender_rpn then Mem.set t.memory ~part Bender_range (min value max_bender_range);
    []
  | Some Volume ->
    let level = value * percent / midi_top in
    Mem.set t.memory ~part Level level;
    p.controls.volume <- level;
    []
  | Some Pan ->
    Mem.set t.memory ~part Pan (value * pan_numerator / pan_denominator);
    []
  | Some Expression ->
    p.controls.expression <- value * percent / midi_top;
    []
  | Some Hold -> set_pedal t part (value >= pedal_down)
  | Some Nrpn ->
    p.nrpn <- true;
    []
  | Some Rpn_lsb ->
    p.nrpn <- false;
    p.rpn <- (p.rpn land (low_byte lsl byte_bits)) lor value;
    []
  | Some Rpn_msb ->
    p.nrpn <- false;
    p.rpn <- (p.rpn land low_byte) lor (value lsl byte_bits);
    []
  | Some Reset_controllers -> reset_controllers t part
  | Some All_notes_off -> [ Notes_off { part; pedal = p.pedal } ]
  | Some Mode ->
    let released = set_pedal t part false in
    released @ [ Notes_off { part; pedal = false } ]

(* Part.cpp:131-134, 244 *)
let bend_centre = 8192
let bend_bits = 14
let bend_semitone = 683

let bend t ~part value =
  t.parts.(part).controls.bend <-
    ((value - bend_centre) * (Mem.patch t.memory ~part).bender_range * bend_semitone) asr bend_bits

(* Part.cpp:214-218 (Synth.cpp:1748-1758 for a patch temp write) and
   Synth.cpp:2040-2046 *)
let apply t = function
  | Mem.Timbre_reloaded p ->
    t.parts.(p).pedal <- false;
    [ Sound_off p ]
  | Mem.Assignment_touched p ->
    let stopped = Sound_off p in
    stopped :: reset_controllers t p

let program t ~part n = List.concat_map (apply t) (Mem.program t.memory ~part n)

(* Synth.cpp:2083-2101 *)
let reset t =
  Stop_all
  :: List.concat
       (List.mapi
          (fun p part ->
            let released = reset_controllers t p in
            part.rpn <- no_rpn;
            released)
          (Array.to_list t.parts))

let sysex t s =
  let outcome = Mem.sysex t.memory s in
  let actions =
    match outcome with
    | Reset -> reset t
    | Written { changes; _ } -> List.concat_map (apply t) changes
    | Ignored | Bad_checksum | Other_command _ -> []
  in
  sync t;
  (outcome, actions)

let event t (e : Midi_parser.event) =
  let each channel f = List.iter (fun part -> f part) (Mem.parts_of_channel t.memory channel) in
  match e with
  | Note_on _ | Note_off _ | Key_pressure _ | Channel_pressure _ -> ()
  | Control { channel; controller; value } -> each channel (fun part -> ignore (control t ~part ~controller ~value))
  | Program { channel; program = n } -> each channel (fun part -> ignore (program t ~part n))
  | Pitch_bend { channel; value } -> each channel (fun part -> bend t ~part value)
  | Sysex s -> ignore (sysex t s)

(* ---------- snapshot ---------- *)

module Io = Midi_state_io

(* The volume and the system values follow from memory ([sync]), so only
   the rest is kept. A bend is kept as the offset it gave: the bender
   range may have changed since. SysEx writes 7 bits, but a profile read
   back from a snapshot may allow a range up to a whole memory byte, so
   the bound is a byte's range: every bend a loaded machine can make is
   saved again. *)
let cell_top = 0xFF
let bend_limit = -((-bend_centre * cell_top * bend_semitone) asr bend_bits)
let rpn_top = 0xFFFF

let save (o : Io.sink) t =
  Mem.save o t.memory;
  Array.iter
    (fun p ->
      o.put_byte ~what:"MT-32 expression" ~lo:0 ~hi:percent p.controls.expression;
      o.put_byte ~what:"MT-32 modulation" ~lo:0 ~hi:midi_top p.controls.modulation;
      o.put_int ~what:"MT-32 bend" ~lo:(-bend_limit) ~hi:bend_limit p.controls.bend;
      Io.put_bool o p.pedal;
      o.put_int ~what:"MT-32 RPN" ~lo:0 ~hi:rpn_top p.rpn;
      Io.put_bool o p.nrpn)
    t.parts

let load (i : Io.source) =
  let memory = Mem.load i in
  let part _ =
    let expression = i.get_byte ~what:"MT-32 expression" ~lo:0 ~hi:percent in
    let modulation = i.get_byte ~what:"MT-32 modulation" ~lo:0 ~hi:midi_top in
    let bend = i.get_int ~what:"MT-32 bend" ~lo:(-bend_limit) ~hi:bend_limit in
    let pedal = Io.get_bool i in
    let rpn = i.get_int ~what:"MT-32 RPN" ~lo:0 ~hi:rpn_top in
    let nrpn = Io.get_bool i in
    { controls = { volume = 0; expression; modulation; bend }; pedal; rpn; nrpn }
  in
  let t = { memory; parts = Array.init Mem.part_count part; system = { master_volume = 0; master_tune = 0 } } in
  sync t;
  t
