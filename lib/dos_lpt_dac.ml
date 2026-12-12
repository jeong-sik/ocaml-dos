type kind = Covox | Disney

let kind_names = [ ("covox", Covox); ("disney", Disney) ]

(* An unsigned 8-bit sample at rest; the data latch and the Disney's FIFO
   start there (DOSBox-staging primes the FIFO with one silent sample). *)
let silence = 0x80
let byte_mask = 0xFF
let to_16_shift = 8

(* The FIFO's places, the front included. *)
let fifo_places = 16

(* Control bit 3 drives pin 17 (SELECT IN) inverted: 1 holds the pin
   low. The pin's rising edge, bit 3 going from 1 to 0, clocks the data
   latch into the FIFO; the Guide strobes with 0Ch, then 04h. Status bit
   6 is pin 10, high while the FIFO is full. *)
let select_bit = 0x08
let full_bit = 0x40

(* The BIOS leaves pin 17 low at power-on (the Guide: "Pin 17 is normally
   set low by the BIOS at power-on and reset"): bit 3 set, with bit 2
   (INIT, active low) high so a printer is not held in reset. *)
let power_on_control = 0x0C

let data_port = 0x378
let status_port = data_port + 1
let control_port = data_port + 2

type fifo = {
  mutable front : int;          (* the DAC's value *)
  mutable queued : int list;    (* behind the front, oldest first, at most 15 *)
  mutable drained : int;
}

type device = Covox_dac | Disney_dac of fifo

type t = {
  mutable data : int;
  mutable control : int;
  device : device;
}

let create kind =
  let device =
    match kind with
    | Covox -> Covox_dac
    | Disney -> Disney_dac { front = silence; queued = []; drained = 0 }
  in
  { data = silence; control = power_on_control; device }

let kind t = match t.device with Covox_dac -> Covox | Disney_dac _ -> Disney

let copy t =
  let device =
    match t.device with
    | Covox_dac -> Covox_dac
    | Disney_dac f -> Disney_dac { f with front = f.front }
  in
  { t with device }

(* ---------- time ---------- *)

let drain_hz = 7000

(* [c * num / den] rounded down, for [c >= 0], without forming [c * num]:
   a machine at 1193 MHz passes 2^62 / 7000 cycles in under a month. *)
let mul_div c ~num ~den = ((c / den) * num) + ((c mod den) * num / den)

let drains_by ~cpu_hz c = mul_div c ~num:drain_hz ~den:cpu_hz

(* the smallest [c] with [c * drain_hz >= k * cpu_hz] *)
let drain_cycle ~cpu_hz k =
  let c = mul_div k ~num:cpu_hz ~den:drain_hz in
  if mul_div c ~num:drain_hz ~den:cpu_hz >= k then c else c + 1

let drained t = match t.device with Covox_dac -> 0 | Disney_dac f -> f.drained

(* [n] drains take [n] samples from behind the front, the last of them
   becoming the front, and leave the rest. *)
let rec drop f n =
  match f.queued with
  | x :: rest when n > 0 ->
    f.front <- x;
    f.queued <- rest;
    drop f (n - 1)
  | [] | _ :: _ -> ()

let pull t ~drain =
  match t.device with
  | Covox_dac -> ()
  | Disney_dac f ->
    if drain < f.drained then invalid_arg "Dos_lpt_dac.pull: a drain already counted";
    drop f (drain - f.drained);
    f.drained <- drain

let step t = pull t ~drain:(drained t + 1)

let waiting t = match t.device with Covox_dac -> false | Disney_dac f -> f.queued <> []

let full f = 1 + List.length f.queued >= fifo_places

(* ---------- ports ---------- *)

let write_data t v = t.data <- v land byte_mask
let read_data t = t.data
let read_control t = t.control

let write_control t ~drain v =
  pull t ~drain;
  let v = v land byte_mask in
  (match t.device with
   | Disney_dac f when t.control land select_bit <> 0 && v land select_bit = 0 && not (full f) ->
     f.queued <- f.queued @ [ t.data ]
   | Disney_dac _ | Covox_dac -> ());
  t.control <- v

let status t ~drain =
  pull t ~drain;
  match t.device with
  | Covox_dac -> 0
  | Disney_dac f -> if full f then full_bit else 0

let output t =
  let v = match t.device with Covox_dac -> t.data | Disney_dac f -> f.front in
  (v - silence) lsl to_16_shift

(* ---------- snapshot ---------- *)

module C = Dos_snap_codec

let kind_r = C.range 0 1
let kind_code = function Covox -> 0 | Disney -> 1
let kind_of_code = function 0 -> Some Covox | 1 -> Some Disney | _ -> None
let queued_r = C.range 0 (fifo_places - 1)

let write_state w t =
  C.put_u8 w ~what:"LPT DAC kind" kind_r (kind_code (kind t));
  C.put_u8 w ~what:"LPT DAC data" C.byte t.data;
  C.put_u8 w ~what:"LPT DAC control" C.byte t.control;
  match t.device with
  | Covox_dac -> ()
  | Disney_dac f ->
    C.put_u8 w ~what:"DSS FIFO front" C.byte f.front;
    C.put_u8 w ~what:"DSS FIFO length" queued_r (List.length f.queued);
    List.iter (C.put_u8 w ~what:"DSS FIFO sample" C.byte) f.queued;
    C.put w ~what:"DSS drains" C.count f.drained

let read_state r =
  let kind =
    match kind_of_code (C.get_u8 r ~what:"LPT DAC kind" kind_r) with
    | Some k -> k
    | None -> C.fail "invalid LPT DAC kind"
  in
  let data = C.get_u8 r ~what:"LPT DAC data" C.byte in
  let control = C.get_u8 r ~what:"LPT DAC control" C.byte in
  let device =
    match kind with
    | Covox -> Covox_dac
    | Disney ->
      let front = C.get_u8 r ~what:"DSS FIFO front" C.byte in
      let n = C.get_u8 r ~what:"DSS FIFO length" queued_r in
      let rec samples k acc =
        if k = 0 then List.rev acc else samples (k - 1) (C.get_u8 r ~what:"DSS FIFO sample" C.byte :: acc)
      in
      let queued = samples n [] in
      let drained = C.get r ~what:"DSS drains" C.count in
      Disney_dac { front; queued; drained }
  in
  { data; control; device }
