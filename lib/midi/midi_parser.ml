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
