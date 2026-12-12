(* One General MIDI channel's settings. See midi_channel.mli. *)

let cc_bank = 0
let cc_modulation = 1
let cc_data = 6
let cc_volume = 7
let cc_pan = 10
let cc_expression = 11
let cc_data_fine = 38
let cc_sustain = 64
let cc_last_pedal = 67 (* soft pedal; 64-67 are the pedals RP-015 releases *)
let cc_nrpn_fine = 98
let cc_nrpn = 99
let cc_rpn_fine = 100
let cc_rpn = 101
let cc_reset_all = 121

let power_on_volume = 100
let centre = 64
let full = 127
let bend_centre = 8192
let fine_centre = 8192 (* RPN 1's 14-bit zero *)
let bend_steps_log2 = 13 (* 8192 steps from the centre to either end *)
let null_half = 0x7F
let seven_bits = 0x7F
let coarse_zero = 64 (* RPN 2's zero, the data byte's middle *)
let controllers = 128
let keys = 128
let default_bend_semitones = 2
let pedal_down = 64
let cents_per_semitone = 100
let q8 = 256

(* RPN numbers *)
let rpn_bend_range = 0
let rpn_fine_tuning = 1
let rpn_coarse_tuning = 2
let rpn_null = (null_half lsl 7) lor null_half

(* Fine tuning: 8192 steps are 100 cents, so a step is 100 * 256 / 8192 =
   25/8 of a 1/256 cent. *)
let fine_q8_num = 25
let fine_q8_shift = 3

type selected =
  | Nothing
  | Rpn of int
  | Nrpn

type t = {
  ctl : int array;
  mutable program : int;
  mutable bank : int;
  mutable pressure : int;
  key_press : int array;
  mutable bend : int;
  mutable selected : selected;
  mutable range_semitones : int;
  mutable range_cents : int;
  mutable fine : int;      (* RPN 1, 14 bits *)
  mutable coarse : int;    (* RPN 2, semitones from 0 *)
}

let power_on t =
  Array.fill t.ctl 0 (Array.length t.ctl) 0;
  t.ctl.(cc_volume) <- power_on_volume;
  t.ctl.(cc_pan) <- centre;
  t.ctl.(cc_expression) <- full;
  t.ctl.(cc_rpn) <- null_half;
  t.ctl.(cc_rpn_fine) <- null_half;
  t.program <- 0;
  t.bank <- 0;
  t.pressure <- 0;
  Array.fill t.key_press 0 (Array.length t.key_press) 0;
  t.bend <- bend_centre;
  t.selected <- Nothing;
  t.range_semitones <- default_bend_semitones;
  t.range_cents <- 0;
  t.fine <- fine_centre;
  t.coarse <- 0

let create () =
  let t =
    { ctl = Array.make controllers 0; program = 0; bank = 0; pressure = 0; key_press = Array.make keys 0;
      bend = bend_centre; selected = Nothing; range_semitones = default_bend_semitones; range_cents = 0;
      fine = fine_centre; coarse = 0 }
  in
  power_on t;
  t

let copy t = { t with ctl = Array.copy t.ctl; key_press = Array.copy t.key_press }
let program t = t.program
let bank t = t.bank

let set_program t p =
  t.program <- p;
  t.bank <- t.ctl.(cc_bank)

let controller t c = t.ctl.(c)
let set_pressure t v = t.pressure <- v
let pressure t = t.pressure
let set_key_pressure t ~key v = t.key_press.(key) <- v
let key_pressure t ~key = t.key_press.(key)
let set_bend t v = t.bend <- v
let bend t = t.bend
let sustained t = t.ctl.(cc_sustain) >= pedal_down

let select_rpn t =
  let n = (t.ctl.(cc_rpn) lsl 7) lor t.ctl.(cc_rpn_fine) in
  t.selected <- (if n = rpn_null then Nothing else Rpn n)

let data_coarse t v =
  match t.selected with
  | Rpn n when n = rpn_bend_range -> t.range_semitones <- v
  | Rpn n when n = rpn_fine_tuning -> t.fine <- (v lsl 7) lor (t.fine land seven_bits)
  | Rpn n when n = rpn_coarse_tuning -> t.coarse <- v - coarse_zero
  | Rpn _ | Nrpn | Nothing -> ()

let data_fine t v =
  match t.selected with
  | Rpn n when n = rpn_bend_range -> t.range_cents <- v
  | Rpn n when n = rpn_fine_tuning -> t.fine <- (t.fine land (seven_bits lsl 7)) lor v
  | Rpn _ | Nrpn | Nothing -> ()

let reset_all_controllers t =
  t.ctl.(cc_modulation) <- 0;
  t.ctl.(cc_expression) <- full;
  for c = cc_sustain to cc_last_pedal do
    t.ctl.(c) <- 0
  done;
  t.pressure <- 0;
  Array.fill t.key_press 0 (Array.length t.key_press) 0;
  t.bend <- bend_centre;
  t.ctl.(cc_rpn) <- null_half;
  t.ctl.(cc_rpn_fine) <- null_half;
  t.selected <- Nothing

let control t c v =
  t.ctl.(c) <- v;
  if c = cc_data then data_coarse t v
  else if c = cc_data_fine then data_fine t v
  else if c = cc_rpn || c = cc_rpn_fine then select_rpn t
  else if c = cc_nrpn || c = cc_nrpn_fine then t.selected <- Nrpn
  else if c = cc_reset_all then reset_all_controllers t

let bend_range_cents t = (t.range_semitones * cents_per_semitone) + t.range_cents

let bend_cents_q8 t = ((t.bend - bend_centre) * bend_range_cents t * q8) asr bend_steps_log2

let tuning_cents_q8 t =
  (t.coarse * cents_per_semitone * q8) + (((t.fine - fine_centre) * fine_q8_num) asr fine_q8_shift)

(* ---------- snapshot ---------- *)

module Io = Midi_state_io

let data_top = 0x7F
let fourteen_top = 16383
let coarse_lo = -coarse_zero
let coarse_hi = data_top - coarse_zero

(* The selected parameter follows from CC101 and CC100 unless an NRPN was
   chosen since: only that is kept. *)
let save (o : Io.sink) t =
  let byte what v = o.put_byte ~what ~lo:0 ~hi:data_top v in
  Array.iter (byte "MIDI controller") t.ctl;
  byte "MIDI program" t.program;
  byte "MIDI bank" t.bank;
  byte "MIDI pressure" t.pressure;
  Array.iter (byte "MIDI key pressure") t.key_press;
  o.put_int ~what:"MIDI pitch bend" ~lo:0 ~hi:fourteen_top t.bend;
  Io.put_bool o (match t.selected with Nrpn -> true | Nothing | Rpn _ -> false);
  byte "MIDI bend range" t.range_semitones;
  byte "MIDI bend range cents" t.range_cents;
  o.put_int ~what:"MIDI fine tuning" ~lo:0 ~hi:fourteen_top t.fine;
  o.put_int ~what:"MIDI coarse tuning" ~lo:coarse_lo ~hi:coarse_hi t.coarse

let load (i : Io.source) =
  let byte what = i.get_byte ~what ~lo:0 ~hi:data_top in
  let t = create () in
  Array.iteri (fun c _ -> t.ctl.(c) <- byte "MIDI controller") t.ctl;
  t.program <- byte "MIDI program";
  t.bank <- byte "MIDI bank";
  t.pressure <- byte "MIDI pressure";
  Array.iteri (fun k _ -> t.key_press.(k) <- byte "MIDI key pressure") t.key_press;
  t.bend <- i.get_int ~what:"MIDI pitch bend" ~lo:0 ~hi:fourteen_top;
  if Io.get_bool i then t.selected <- Nrpn else select_rpn t;
  t.range_semitones <- byte "MIDI bend range";
  t.range_cents <- byte "MIDI bend range cents";
  t.fine <- i.get_int ~what:"MIDI fine tuning" ~lo:0 ~hi:fourteen_top;
  t.coarse <- i.get_int ~what:"MIDI coarse tuning" ~lo:coarse_lo ~hi:coarse_hi;
  t
