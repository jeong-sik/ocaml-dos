(* MIDI bytes as messages. See midi_parser.mli. *)

type event =
  | Note_off of { channel : int; key : int; velocity : int }
  | Note_on of { channel : int; key : int; velocity : int }
  | Key_pressure of { channel : int; key : int; pressure : int }
  | Control of { channel : int; controller : int; value : int }
  | Program of { channel : int; program : int }
  | Channel_pressure of { channel : int; pressure : int }
  | Pitch_bend of { channel : int; value : int }
  | Sysex of string

let sysex_limit = 65536

let first_status = 0x80
let first_system = 0xF0
let first_real_time = 0xF8
let sysex_start = 0xF0
let sysex_end = 0xF7
let channel_mask = 0x0F
let kind_shift = 4
let sysex_capacity = 256 (* bytes kept ready; a longer message grows the buffer *)

(* MIDI 1.0: a note on of velocity 0 is a note off of velocity 40h. *)
let implied_off_velocity = 0x40

type kind =
  | Off
  | On
  | Key_press
  | Controller
  | Program_change
  | Chan_press
  | Bend

(* The high nibble of a channel status byte, 8-E. *)
let kind_of_status s =
  match s lsr kind_shift with
  | 0x8 -> Off
  | 0x9 -> On
  | 0xA -> Key_press
  | 0xB -> Controller
  | 0xC -> Program_change
  | 0xD -> Chan_press
  | 0xE -> Bend
  | _ -> invalid_arg "Midi_parser: not a channel status byte"

let two_data_bytes = function
  | Off | On | Key_press | Controller | Bend -> true
  | Program_change | Chan_press -> false

type status = { kind : kind; channel : int }

type state =
  | Ready                            (* the next data byte starts a message *)
  | Second of status * int           (* the first data byte has come *)
  | Exclusive                        (* inside F0h ... *)
  | Too_long                         (* inside an F0h message past the limit *)

type t = {
  mutable running : status option;
  mutable state : state;
  sysex : Buffer.t;
  mutable dropped : int;
}

let create () = { running = None; state = Ready; sysex = Buffer.create sysex_capacity; dropped = 0 }

let dropped_sysex t = t.dropped

let message { kind; channel } d1 d2 =
  match kind with
  | Off -> Note_off { channel; key = d1; velocity = d2 }
  | On ->
    if d2 = 0 then Note_off { channel; key = d1; velocity = implied_off_velocity }
    else Note_on { channel; key = d1; velocity = d2 }
  | Key_press -> Key_pressure { channel; key = d1; pressure = d2 }
  | Controller -> Control { channel; controller = d1; value = d2 }
  | Program_change -> Program { channel; program = d1 }
  | Chan_press -> Channel_pressure { channel; pressure = d1 }
  | Bend -> Pitch_bend { channel; value = d1 lor (d2 lsl 7) }

(* A status byte that is not real time ends a system exclusive message:
   F7h completes it, any other cuts it off and it is dropped. *)
let end_exclusive t b =
  match t.state with
  | Exclusive ->
    let s = Buffer.contents t.sysex in
    Buffer.reset t.sysex;
    if b = sysex_end then Some (Sysex s)
    else begin
      t.dropped <- t.dropped + 1;
      None
    end
  | Too_long | Ready | Second _ -> None

let status_byte t b =
  let ended = end_exclusive t b in
  if b < first_system then begin
    t.running <- Some { kind = kind_of_status b; channel = b land channel_mask };
    t.state <- Ready
  end
  else begin
    (* System exclusive and system common messages cancel running status,
       so the data bytes of F1h-F3h find nothing remembered and are
       dropped. *)
    t.running <- None;
    t.state <- (if b = sysex_start then Exclusive else Ready)
  end;
  ended

let data_byte t d =
  match t.state with
  | Exclusive ->
    if Buffer.length t.sysex >= sysex_limit then begin
      Buffer.reset t.sysex;
      t.dropped <- t.dropped + 1;
      t.state <- Too_long
    end
    else Buffer.add_char t.sysex (Char.chr d);
    None
  | Too_long -> None
  | Second (st, d1) ->
    t.state <- Ready;
    Some (message st d1 d)
  | Ready ->
    (match t.running with
     | None -> None
     | Some st ->
       if two_data_bytes st.kind then begin
         t.state <- Second (st, d);
         None
       end
       else Some (message st d 0))

let feed t b =
  if b < 0 || b > 0xFF then invalid_arg "Midi_parser.feed: not a byte";
  if b >= first_real_time then None
  else if b >= first_status then status_byte t b
  else data_byte t b

let copy t =
  let sysex = Buffer.create sysex_capacity in
  Buffer.add_buffer sysex t.sysex;
  { t with sysex }

(* ---------- snapshot ---------- *)

module Io = Midi_state_io

let last_channel_status = first_system - 1
let data_top = 0x7F
let status_of_byte b = { kind = kind_of_status b; channel = b land channel_mask }

let byte_of_status { kind; channel } =
  let high =
    match kind with
    | Off -> 0x8
    | On -> 0x9
    | Key_press -> 0xA
    | Controller -> 0xB
    | Program_change -> 0xC
    | Chan_press -> 0xD
    | Bend -> 0xE
  in
  (high lsl kind_shift) lor channel

(* state tags *)
let ready = 0
let second = 1
let exclusive = 2
let too_long = 3

let save (o : Io.sink) t =
  (match t.running with
   | None -> Io.put_bool o false
   | Some st ->
     Io.put_bool o true;
     o.put_byte ~what:"MIDI running status" ~lo:first_status ~hi:last_channel_status (byte_of_status st));
  let tag what = o.put_byte ~what:"MIDI parser state" ~lo:ready ~hi:too_long what in
  (match t.state with
   | Ready -> tag ready
   | Second (_, d1) ->
     (* the status is the running status: a status byte leaves Second *)
     tag second;
     o.put_byte ~what:"MIDI first data byte" ~lo:0 ~hi:data_top d1
   | Exclusive ->
     tag exclusive;
     o.put_string (Buffer.contents t.sysex)
   | Too_long -> tag too_long);
  o.put_int ~what:"MIDI dropped SysEx" ~lo:0 ~hi:max_int t.dropped

let load (i : Io.source) =
  let running =
    if Io.get_bool i then
      Some (status_of_byte (i.get_byte ~what:"MIDI running status" ~lo:first_status ~hi:last_channel_status))
    else None
  in
  let t = create () in
  t.running <- running;
  let tag = i.get_byte ~what:"MIDI parser state" ~lo:ready ~hi:too_long in
  t.state <-
    (if tag = ready then Ready
     else if tag = second then begin
       let d1 = i.get_byte ~what:"MIDI first data byte" ~lo:0 ~hi:data_top in
       match running with
       | Some st when two_data_bytes st.kind -> Second (st, d1)
       | Some _ | None -> i.fail "a MIDI data byte waits for a second under no two-byte status"
     end
     else if tag = exclusive then begin
       let s = i.get_string () in
       if String.length s > sysex_limit || String.exists (fun c -> Char.code c > data_top) s then
         i.fail "a MIDI system exclusive message in progress is not 7-bit data within the limit";
       Buffer.add_string t.sysex s;
       Exclusive
     end
     else Too_long);
  (match (t.state, running) with
   | (Exclusive | Too_long), Some _ -> i.fail "running status inside a MIDI system exclusive message"
   | (Exclusive | Too_long | Ready | Second _), _ -> ());
  t.dropped <- i.get_int ~what:"MIDI dropped SysEx" ~lo:0 ~hi:max_int;
  t
