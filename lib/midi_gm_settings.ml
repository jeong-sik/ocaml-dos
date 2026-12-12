(* What MIDI messages leave behind in a General MIDI module. See
   midi_gm_settings.mli. *)

module C = Midi_channel

let channels = 16
let full_volume = 16383

type t = { channel : C.t array; mutable master_volume : int }

let create () = { channel = Array.init channels (fun _ -> C.create ()); master_volume = full_volume }
let copy t = { channel = Array.map C.copy t.channel; master_volume = t.master_volume }
let channel t ch = t.channel.(ch)
let master_volume t = t.master_volume

(* GM Level 1 System On and the MMA's master volume *)
let universal_non_real_time = 0x7E
let universal_real_time = 0x7F
let general_midi = 0x09
let gm_on = 0x01
let device_control = 0x04
let master_volume_message = 0x01
let seven = 7

let sysex t s =
  let b i = if i < String.length s then Char.code s.[i] else -1 in
  if b 0 = universal_non_real_time && b 2 = general_midi && b 3 = gm_on then begin
    Array.iter C.power_on t.channel;
    t.master_volume <- full_volume;
    true
  end
  else begin
    if b 0 = universal_real_time && b 2 = device_control && b 3 = master_volume_message && b 5 >= 0 then
      t.master_volume <- b 4 lor (b 5 lsl seven);
    false
  end

let event t (e : Midi_parser.event) =
  match e with
  | Note_on _ | Note_off _ -> false
  | Control { channel; controller; value } ->
    C.control t.channel.(channel) controller value;
    false
  | Program { channel; program } ->
    C.set_program t.channel.(channel) program;
    false
  | Channel_pressure { channel; pressure } ->
    C.set_pressure t.channel.(channel) pressure;
    false
  | Key_pressure { channel; key; pressure } ->
    C.set_key_pressure t.channel.(channel) ~key pressure;
    false
  | Pitch_bend { channel; value } ->
    C.set_bend t.channel.(channel) value;
    false
  | Sysex s -> sysex t s

(* ---------- snapshot ---------- *)

module Io = Midi_state_io

let save (o : Io.sink) t =
  o.put_int ~what:"GM master volume" ~lo:0 ~hi:full_volume t.master_volume;
  Array.iter (C.save o) t.channel

let load (i : Io.source) =
  let master_volume = i.get_int ~what:"GM master volume" ~lo:0 ~hi:full_volume in
  { channel = Array.init channels (fun _ -> C.load i); master_volume }
