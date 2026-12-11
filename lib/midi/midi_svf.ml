(* A two-pole resonant low-pass state variable filter in integers. See
   midi_svf.mli.

   With g = tan (pi fc / fs) and k = 1 / Q, the trapezoidal SVF is

     v3 = v0 - ic2          a1 = 1 / (1 + g (g + k))
     v1 = a1 ic1 + a2 v3    a2 = g a1
     v2 = ic2 + a2 ic1 + a3 v3      a3 = g a2
     ic1 = 2 v1 - ic1;  ic2 = 2 v2 - ic2;  low-pass out = v2

   g reaches 6.3 at 0.45 of the rate, too wide for Q30. With s and c the
   sine and cosine of pi fc / fs, g = s / c and the three coefficients
   are c^2 / D, s c / D and s^2 / D with D = 1 + s c k: every factor lies
   in 0..1 (k up to sqrt 2), so all fit Q30.

   At DC the state settles where v3 = 0 and v2 = v0 whatever the
   coefficients' rounding, so the gain at DC is exact. *)

let q30 = Midi_tables.q30
let q30_bits = 30
let round30 x = (x + (1 lsl (q30_bits - 1))) asr q30_bits
let div_round a b = (a + (b / 2)) / b

(* The state carries 8 bits below a sample's step and stops at 256 times
   a 16-bit full scale: 2^15 x 2^8 x 2^8 = 2^31. A coefficient (at most
   2^30) times a state stays below 2^61, the sums below OCaml's 2^62. *)
let state_bits = 8
let limit = 1 lsl 31
let saturate v = if v > limit then limit else if v < -limit then -limit else v

(* sqrt 2 in Q30: k for Q = 1/sqrt 2 *)
let sqrt2_q30 = 1518500250

(* the sine table's step: 2^16 to the turn, so 2^16 more bits of the
   2^-32 phase are between two entries *)
let between_entries = 16
let entry_mask = (1 lsl between_entries) - 1

(* sin or cos of a phase in 2^-32 of a turn, straight between two table
   entries: the table's 2^-16 turn is too coarse for a low cutoff, whose
   angle is a few entries *)
let fine f phase =
  let i = phase asr between_entries and frac = phase land entry_mask in
  let a = f i and b = f (i + 1) in
  a + (((b - a) * frac) asr between_entries)

type t = {
  mutable a1 : int;
  mutable a2 : int;
  mutable a3 : int;
  mutable dc : int;     (* Q30 gain at DC *)
  mutable ic1 : int;
  mutable ic2 : int;
}

let create () = { a1 = q30; a2 = 0; a3 = 0; dc = q30; ic1 = 0; ic2 = 0 }

let set t ~turns ~q_cb_q8 =
  (* pi fc / fs is half the turn fc / fs *)
  let half = turns asr 1 in
  let s = fine Midi_tables.sin_q30 half and c = fine Midi_tables.cos_q30 half in
  let k = if q_cb_q8 > 0 then Midi_tables.gain_q30 ~cb_q8:q_cb_q8 else sqrt2_q30 in
  let sc = round30 (s * c) in
  let d = q30 + round30 (sc * k) in
  t.a1 <- div_round (round30 (c * c) lsl q30_bits) d;
  t.a2 <- div_round (sc lsl q30_bits) d;
  t.a3 <- div_round (round30 (s * s) lsl q30_bits) d;
  t.dc <- (if q_cb_q8 > 0 then Midi_tables.gain_q30 ~cb_q8:(q_cb_q8 / 2) else q30)

let input t x = round30 (x * t.dc) lsl state_bits

let prime t x =
  t.ic1 <- 0;
  t.ic2 <- saturate (input t x)

let run t x =
  let v3 = input t x - t.ic2 in
  let v1 = round30 (t.a1 * t.ic1) + round30 (t.a2 * v3) in
  let v2 = t.ic2 + round30 (t.a2 * t.ic1) + round30 (t.a3 * v3) in
  t.ic1 <- saturate ((2 * v1) - t.ic1);
  t.ic2 <- saturate ((2 * v2) - t.ic2);
  v2 asr state_bits
