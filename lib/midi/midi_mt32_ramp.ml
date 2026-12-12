(* An LA32 ramp. See midi_mt32_ramp.mli. *)

let fraction_bits = 18
let interrupt_delay = 7
let down_bit = 0x80
let speed_mask = 0x7F
let byte_max = 0xFF

type t = {
  mutable value : int;
  mutable target : int;
  mutable step : int; (* 0: holding *)
  mutable down : bool;
  mutable countdown : int; (* samples to the interrupt; 0: none pending *)
  mutable raised : bool;
}

let create () = { value = 0; target = 0; step = 0; down = false; countdown = 0; raised = false }

let reset r =
  r.value <- 0;
  r.target <- 0;
  r.step <- 0;
  r.down <- false;
  r.countdown <- 0;
  r.raised <- false

let start r ~target ~increment =
  if target < 0 || target > byte_max then invalid_arg "Midi_mt32_ramp.start: target";
  if increment < 0 || increment > byte_max then invalid_arg "Midi_mt32_ramp.start: increment";
  r.target <- target lsl fraction_bits;
  r.down <- increment land down_bit <> 0;
  r.step <-
    (if increment = 0 then 0
     else Midi_mt32_tables.ramp_step (increment land speed_mask) + if r.down then 1 else 0);
  r.countdown <- 0;
  r.raised <- false

let next r =
  r.raised <- false;
  if r.countdown > 0 then begin
    r.countdown <- r.countdown - 1;
    if r.countdown = 0 then r.raised <- true
  end
  else if r.step <> 0 then begin
    let moved = if r.down then r.value - r.step else r.value + r.step in
    let arrived = if r.down then moved <= r.target else moved >= r.target in
    if arrived then begin
      r.value <- r.target;
      r.countdown <- interrupt_delay
    end
    else r.value <- moved
  end;
  r.value

let interrupt r = r.raised
