(* The MT-32 device. See midi_mt32.mli. *)

module Parts = Midi_mt32_parts
module Mem = Midi_mt32_memory

let chip_rate = 32000

(* The LA32's output reaches the DAC one bit up (Synth.cpp:2583-2588,
   Munt's NICE mode, without the real units' wrap on overflow) *)
let output_gain = 2

(* Munt's queue is a ring of 1024 that keeps one slot free
   (globals.h:117, Synth.cpp:2270-2273) *)
let queue_limit = 1023

type t = {
  rate : int;
  parts : Parts.t;
  queue : Midi_parser.event Queue.t;
  mutable waiting : (Midi_parser.event * int) option;
      (* a channel message that a cut held up, and the index among the
         channel's parts to play it again from *)
  mutable dropped : int;
  mutable overflowed : int;
  (* The next output sample lies at chip sample [at + phase / rate],
     counted from the chip sample at or before the first output sample;
     the next chip sample to make is [made], the last two made [before]
     and [latest]. *)
  mutable at : int;
  mutable phase : int;
  mutable made : int;
  mutable before_l : int;
  mutable before_r : int;
  mutable latest_l : int;
  mutable latest_r : int;
  mutable left : int;
  mutable right : int;
}

(* [x / d] rounded up; [d] is positive *)
let ceil_div x d = if x > 0 then (x + d - 1) / d else -(-x / d)

let create ~rate ~tick ?settings rom =
  if rate <= 0 then invalid_arg "Midi_mt32.create: rate must be positive";
  if tick < 0 then invalid_arg "Midi_mt32.create: tick must not be negative";
  let phase = (tick mod rate * chip_rate) mod rate in
  {
    rate;
    parts = Parts.create ?settings rom;
    queue = Queue.create ();
    waiting = None;
    dropped = 0;
    overflowed = 0;
    at = 0;
    phase;
    (* As a device made at tick 0 that stayed silent: the output sample
       before the first made the chip samples up to the one at or after
       it, chip_rate / rate earlier *)
    made = (if tick = 0 then 0 else 1 + ceil_div (phase - chip_rate) rate);
    before_l = 0;
    before_r = 0;
    latest_l = 0;
    latest_r = 0;
    left = 0;
    right = 0;
  }

let held t = Queue.length t.queue + (match t.waiting with Some _ -> 1 | None -> 0)

let event t e = if held t < queue_limit then Queue.add e t.queue else t.overflowed <- t.overflowed + 1
let settings t = Parts.settings t.parts
let left t = t.left
let right t = t.right
let dropped_bytes t = t.dropped
let overflowed t = t.overflowed
let notes t ~part = Parts.notes t.parts ~part

(* The channel's parts from index [from] on; a part left cutting a note
   holds the message up from that part (Synth.cpp:1193-1210) *)
let on_channel t e ~from channel act =
  let rec go i = function
    | [] -> ()
    | part :: rest ->
      act part;
      if Parts.aborting t.parts then t.waiting <- Some (e, i) else go (i + 1) rest
  in
  go from (List.filteri (fun i _ -> i >= from) (Mem.parts_of_channel (Parts.memory t.parts) channel))

(* Synth.cpp:1225-1320 *)
let play t e ~from =
  let p = t.parts in
  match (e : Midi_parser.event) with
  | Note_off { channel; key; velocity = _ } -> on_channel t e ~from channel (fun part -> Parts.note_off p ~part ~key)
  | Note_on { channel; key; velocity } -> on_channel t e ~from channel (fun part -> Parts.note_on p ~part ~key ~velocity)
  | Control { channel; controller; value } ->
    on_channel t e ~from channel (fun part -> Parts.control p ~part ~controller ~value)
  | Program { channel; program } -> on_channel t e ~from channel (fun part -> Parts.program p ~part program)
  | Pitch_bend { channel; value } -> on_channel t e ~from channel (fun part -> Parts.bend p ~part value)
  | Key_pressure _ | Channel_pressure _ -> ()
  | Sysex s -> (
    match Parts.sysex p s with
    | Written { dropped; changes = _ } -> t.dropped <- t.dropped + dropped
    | Ignored | Bad_checksum | Other_command _ | Reset -> ())

(* Synth.cpp:2450-2480: one event, unless a cut is under way, then one
   sample *)
let chip_sample t =
  if not (Parts.aborting t.parts) then begin
    match t.waiting with
    | Some (e, from) ->
      t.waiting <- None;
      play t e ~from
    | None -> Option.iter (fun e -> play t e ~from:0) (Queue.take_opt t.queue)
  end;
  Parts.next t.parts;
  t.before_l <- t.latest_l;
  t.before_r <- t.latest_r;
  t.latest_l <- Parts.left t.parts * output_gain;
  t.latest_r <- Parts.right t.parts * output_gain;
  t.made <- t.made + 1

(* [x / d] to the nearest whole number, halves up; [d] is positive *)
let nearest x d =
  let y = (2 * x) + d and d2 = 2 * d in
  if y >= 0 then y / d2 else -((d2 - 1 - y) / d2)

let render t =
  let last = if t.phase = 0 then t.at else t.at + 1 in
  while t.made <= last do
    chip_sample t
  done;
  let line a b = if t.phase = 0 then b else nearest ((a * (t.rate - t.phase)) + (b * t.phase)) t.rate in
  t.left <- line t.before_l t.latest_l;
  t.right <- line t.before_r t.latest_r;
  let p = t.phase + chip_rate in
  t.at <- t.at + (p / t.rate);
  t.phase <- p mod t.rate
