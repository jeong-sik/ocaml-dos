(* A two-pole resonant low-pass filter in integers, the SoundFont 2 voice's
   filter (9.1.3). The coefficients are the low-pass of R. Bristow-Johnson's
   "Audio EQ Cookbook"; the resonance and the DC gain follow 9.1.3: the
   peak stands the resonance in cB above the DC gain, and the DC gain sits
   half the resonance below unity.

   Q from a resonance of r cB: 9.1.3 makes 0 cB flat up to the cutoff,
   which is Q = 1/sqrt 2; each cB above raises Q as the peak does, so
   1 / 2Q = 10^(-r / 200) / sqrt 2. *)

let q30 = Midi_tables.q30
let q30_bits = 30

(* Coefficients are Q28 (|a1| < 2 needs 30 bits with the sign) and the
   states carry 8 bits below a sample's step: at a 48 dB resonance peak a
   full-scale sample is 2^31 in the state, and each product stays below
   2^60, the four of them below OCaml's 2^62. *)
let coef_bits = 28
let state_bits = 8
let to_coef x = x asr (q30_bits - coef_bits)

(* 1 / sqrt 2 in Q30 *)
let inv_sqrt2_q30 = 759250125

type t = {
  mutable b0 : int;
  mutable b1 : int;
  mutable a1 : int;
  mutable a2 : int;
  mutable x1 : int;
  mutable x2 : int;
  mutable y1 : int;
  mutable y2 : int;
}

let create () = { b0 = 0; b1 = 0; a1 = 0; a2 = 0; x1 = 0; x2 = 0; y1 = 0; y2 = 0 }

let reset t =
  t.x1 <- 0;
  t.x2 <- 0;
  t.y1 <- 0;
  t.y2 <- 0

(* [turns]: the cutoff over the sample rate, in 2^-32; [q_cb_q8]: the
   resonance in 1/256 cB. *)
let set t ~turns ~q_cb_q8 =
  let phase = turns asr (32 - 16) in
  let s = Midi_tables.sin_q30 phase and c = Midi_tables.cos_q30 phase in
  let inv_2q = (Midi_tables.gain_q30 ~cb_q8:q_cb_q8 * inv_sqrt2_q30) asr q30_bits in
  let alpha = (s * inv_2q) asr q30_bits in
  let a0 = q30 + alpha in
  let dc = Midi_tables.gain_q30 ~cb_q8:(q_cb_q8 / 2) in
  let one_minus_c = q30 - c in
  (* b0 = b2 = (1 - cos) / 2, b1 = 1 - cos, all over a0 *)
  let b1 = one_minus_c * q30 / a0 in
  t.b1 <- to_coef ((b1 * dc) asr q30_bits);
  t.b0 <- t.b1 / 2;
  t.a1 <- to_coef (-2 * c * q30 / a0);
  t.a2 <- to_coef ((q30 - alpha) * q30 / a0)

let run t x =
  let x = x lsl state_bits in
  let acc = (t.b0 * (x + t.x2)) + (t.b1 * t.x1) - (t.a1 * t.y1) - (t.a2 * t.y2) in
  let y = acc asr coef_bits in
  t.x2 <- t.x1;
  t.x1 <- x;
  t.y2 <- t.y1;
  t.y1 <- y;
  y asr state_bits
