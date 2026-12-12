(* One partial while it sounds. See midi_mt32_partial.mli. *)

module N = Midi_mt32_note
module T = Midi_mt32_tables
module W = Midi_mt32_wave

type t = {
  index : int;
  note : N.t;
  wave : W.t;
  tva : Midi_mt32_tva.t;
  tvf : Midi_mt32_tvf.t;
  tvp : Midi_mt32_tvp.t;
  pcm : bool;
  left : int;  (** pan shares in 1/2^{!pan_bits}, signed *)
  right : int;
  (* What the wave generator was last given; -1 before the first sample,
     so that the first sample gives all three (Partial.cpp:255). *)
  mutable attenuation : int;
  mutable pitch : int;
  mutable cutoff : int;
}

(* Partial.cpp:225-230 *)
let middle_velocity = 64
let pulse_velocity_centre = 7
let pulse_width_max = 255

let pulse_width (n : N.t) =
  let w = n.partial.wg in
  let v = ((n.velocity - middle_velocity) * (w.pulse_velocity - pulse_velocity_centre)) + T.pulse_width w.pulse_width in
  max 0 (min pulse_width_max v)

let pan_steps = 14
let pan_bits = 13
let sign_turned = 4 (* the index bit of the partials mixed with the sign turned over *)
let not_yet = -1

let start ~index rom (n : N.t) ~pan =
  let wave = W.create () in
  (match n.pcm with
   | Some w -> W.start_pcm wave rom w ~interpolated:(not n.ring_slave)
   | None ->
     W.start_synth wave
       ~sawtooth:(n.partial.wg.waveform land 1 = 1)
       ~pulse_width:(pulse_width n) ~resonance:(n.partial.tvf.resonance + 1));
  let tva = Midi_mt32_tva.create () and tvp = Midi_mt32_tvp.create () and tvf = Midi_mt32_tvf.create () in
  Midi_mt32_tva.reset tva n;
  Midi_mt32_tvp.reset tvp n;
  Midi_mt32_tvf.reset tvf n ~base_pitch:(Midi_mt32_tvp.base_pitch n);
  let sign = if index land sign_turned = 0 then 1 else -1 in
  {
    index;
    note = n;
    wave;
    tva;
    tvf;
    tvp;
    pcm = Option.is_some n.pcm;
    left = sign * T.pan_factor pan;
    right = sign * T.pan_factor (pan_steps - pan);
    attenuation = not_yet;
    pitch = not_yet;
    cutoff = not_yet;
  }

let index t = t.index
let sounding t = Midi_mt32_tva.playing t.tva && W.active t.wave

(* Partial.cpp:261-300, 365-376 *)
let next t =
  let n = t.note in
  let a = Midi_mt32_tva.next t.tva n in
  if a <> t.attenuation then begin
    t.attenuation <- a;
    W.set_attenuation t.wave a
  end;
  if Midi_mt32_tvp.next t.tvp n then Midi_mt32_tva.recalc_sustain t.tva n;
  let p = Midi_mt32_tvp.pitch t.tvp in
  if p <> t.pitch then begin
    t.pitch <- p;
    W.set_pitch t.wave p
  end;
  if not t.pcm then begin
    let c = Midi_mt32_tvf.next t.tvf n in
    if c <> t.cutoff then begin
      t.cutoff <- c;
      W.set_cutoff t.wave c
    end
  end;
  W.next t.wave

let left t s = (s * t.left) asr pan_bits
let right t s = (s * t.right) asr pan_bits

let start_decay t =
  Midi_mt32_tva.start_decay t.tva t.note;
  Midi_mt32_tvp.start_decay t.tvp;
  Midi_mt32_tvf.start_decay t.tvf t.note

let start_abort t = Midi_mt32_tva.start_abort t.tva
