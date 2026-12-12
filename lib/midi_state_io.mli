(** How the MIDI settings are written into a snapshot and read back
    (RFC 0009 「스냅숏」). The settings name each value and its range;
    the snapshot's codec gives these functions, so a value outside its
    range is refused where it is written and where it is read, as for
    every other part of the machine. *)

type sink = {
  put_int : what:string -> lo:int -> hi:int -> int -> unit;
  put_byte : what:string -> lo:int -> hi:int -> int -> unit;
      (** one byte; [0 <= lo <= hi <= 255] *)
  put_string : string -> unit;
}

type source = {
  get_int : what:string -> lo:int -> hi:int -> int;
  get_byte : what:string -> lo:int -> hi:int -> int;
  get_string : unit -> string;
  fail : 'a. string -> 'a;  (** the bytes hold no settings *)
}

val put_bool : sink -> bool -> unit
val get_bool : source -> bool
