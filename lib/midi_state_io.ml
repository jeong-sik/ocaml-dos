(* How the MIDI settings are written and read. See midi_state_io.mli. *)

type sink = {
  put_int : what:string -> lo:int -> hi:int -> int -> unit;
  put_byte : what:string -> lo:int -> hi:int -> int -> unit;
  put_string : string -> unit;
}

type source = {
  get_int : what:string -> lo:int -> hi:int -> int;
  get_byte : what:string -> lo:int -> hi:int -> int;
  get_string : unit -> string;
  fail : 'a. string -> 'a;
}

let put_bool s b = s.put_byte ~what:"MIDI flag" ~lo:0 ~hi:1 (Bool.to_int b)
let get_bool s = s.get_byte ~what:"MIDI flag" ~lo:0 ~hi:1 = 1
