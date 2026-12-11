(* One SoundFont 2 voice. See midi_gm_voice.mli; section numbers are the
   SoundFont 2.04 specification's. *)

module G = Midi_sf2
module E = Midi_gm_env

let block = 16
let q15_bits = 15
let q16 = Midi_tables.q16
let q30_bits = 30
(* A position is a point index with 24 fraction bits: a bank of 2^38
   points still fits, and a step is still finer than 1e-7 of a point. *)
let point_bits = 24
let frac8_shift = point_bits - 8
let q8 = 1 lsl Midi_tables.frac_bits (* 1/256 units *)

(* ---------- interpolation ---------- *)

(* Catmull-Rom weights of the points before, at, after and two after the
   position, for a fraction i/256 of a point, in Q15. With t = i/256 the
   weights times 2 x 256^3 = 2^25 are whole numbers, so the table is
   integer arithmetic only:
     w-1 = (-t^3 + 2t^2 - t)/2      w0 = (3t^3 - 5t^2 + 2)/2
     w1 = (-3t^3 + 4t^2 + t)/2      w2 = (t^3 - t^2)/2
   The four add up to 1; after rounding w0 takes what the others leave,
   so a constant sample stays exactly constant at every fraction. *)
let steps = 256
let weight_shift = 25 - q15_bits

let weights =
  let n = steps in
  let round x = (x + (1 lsl (weight_shift - 1))) asr weight_shift in
  Array.init steps (fun i ->
      let i2 = i * i * n and i3 = i * i * i and i1 = i * n * n in
      let before = round (-i3 + (2 * i2) - i1)
      and after = round ((-3 * i3) + (4 * i2) + i1)
      and after2 = round (i3 - i2) in
      [| before; (1 lsl q15_bits) - before - after - after2; after; after2 |])

(* ---------- limits of 8.1.3 ---------- *)

let min_tc = -12000
let max_delay_tc = 5000
let max_time_tc = 8000
let max_sustain_cb = 1440
let max_mod_sustain = 1000          (* 0.1% *)
let min_fc = 1500
let min_lfo_cents = -16000
let max_lfo_cents = 4500
let max_fc = 13500
let max_q_cb = 960
let max_pan = 500
let pan_span = 1000
let max_scale = 1200
let key_centre = 60                 (* keynumTo* scale from key 60 *)
let cents_per_semitone = 100
let coarse_unit = 32768             (* 8.1.2: coarse offsets are 32768 points *)
(* 10 octaves (8.1.3's widest modulation): a 96 kHz sample up ten octaves
   still steps below 2^59 *)
let max_pitch_cents = 12000
let nyquist_share_num = 45          (* the cutoff stays below 0.45 of the rate *)

let clamp lo hi v = if v < lo then lo else if v > hi then hi else v

type loop = No_loop | Loop | Loop_until_release

type t = {
  bank : G.t;
  rate : int;
  mutable active : bool;
  mutable channel : int;
  mutable key : int;
  mutable key_eff : int;
  mutable vel_eff : int;
  mutable order : int;
  mutable held : bool;
  mutable excl : int;
  gens : int array;
  eff : int array;                  (* generators plus modulators, in 1/256 unit *)
  mutable mods : Midi_sf2_mod.t list;
  mutable sample_rate : int;
  mutable root : int;
  mutable correction : int;
  mutable first : int;
  mutable stop : int;
  mutable loop_start : int;
  mutable loop_end : int;
  mutable loop : loop;
  mutable pos : int;                (* point index with point_bits fraction bits *)
  mutable step : int;
  mutable pitch : int;              (* cents in 1/256: key, tuning, bend *)
  vol : E.Vol.t;
  menv : E.Mod.t;
  mlfo : E.Lfo.t;
  vlfo : E.Lfo.t;
  filter : Midi_svf.t;
  mutable filtered : bool;          (* decided at the note's start *)
  mutable amp : int;                (* Q30 *)
  mutable amp_step : int;
  mutable target : int;
  mutable to_right : int;           (* Q15 share of the level on the right *)
  mutable left_in_block : int;
}

let create bank ~rate =
  { bank; rate; active = false; channel = 0; key = 0; key_eff = 0; vel_eff = 0; order = 0;
    held = false; excl = 0; gens = Array.make G.gen_count 0; eff = Array.make G.gen_count 0;
    mods = []; sample_rate = 1; root = 0; correction = 0; first = 0; stop = 0; loop_start = 0;
    loop_end = 0; loop = No_loop; pos = 0; step = 0; pitch = 0; vol = E.Vol.create ();
    menv = E.Mod.create (); mlfo = E.Lfo.create (); vlfo = E.Lfo.create ();
    filter = Midi_svf.create (); filtered = false; amp = 0; amp_step = 0; target = 0;
    to_right = 0; left_in_block = 0 }

let active t = t.active
let channel t = t.channel
let key t = t.key
let order t = t.order
let exclusive_class t = t.excl
let releasing t = E.Vol.releasing t.vol
let held_by_pedal t = t.held
let loudness t = t.target

(* the effective value of a generator in its own unit *)
let unit_of t g = t.eff.(g) asr Midi_tables.frac_bits

(* ---------- what the controllers decide ---------- *)

let wide x q = (x * q) asr 16 (* a Q16 LFO or envelope times a 1/256 amount *)

let set_filter t =
  let menv = E.Mod.level_q16 t.menv and mlfo = E.Lfo.value_q16 t.mlfo in
  let fc =
    t.eff.(G.gen_filter_fc) + wide mlfo t.eff.(G.gen_mod_lfo_to_fc) + wide menv t.eff.(G.gen_mod_env_to_fc)
  in
  let fc = clamp (min_fc * q8) (max_fc * q8) fc in
  let turns = E.turns_q32 ~rate:t.rate ~cents_q8:fc in
  let limit = (1 lsl 32) / 100 * nyquist_share_num in
  Midi_svf.set t.filter ~turns:(min turns limit) ~q_cb_q8:(clamp 0 (max_q_cb * q8) t.eff.(G.gen_filter_q))
    ~glide:block

let modulate t ch =
  Array.iteri (fun g v -> t.eff.(g) <- v lsl Midi_tables.frac_bits) t.gens;
  List.iter
    (fun m ->
      let d = Midi_sf2_mod.dest m in
      t.eff.(d) <- t.eff.(d) + Midi_sf2_mod.value_q8 m ~velocity:t.vel_eff ~key:t.key_eff ch)
    t.mods;
  let scale = clamp 0 max_scale t.gens.(G.gen_scale_tuning) in
  t.pitch <-
    (scale * (t.key_eff - t.root) * q8)
    + (t.eff.(G.gen_coarse_tune) * cents_per_semitone)
    + t.eff.(G.gen_fine_tune)
    + (t.correction * q8)
    + Midi_channel.bend_cents_q8 ch
    + Midi_channel.tuning_cents_q8 ch;
  let pan = clamp (-max_pan) max_pan (unit_of t G.gen_pan) in
  t.to_right <- (pan + max_pan) * (1 lsl q15_bits) / pan_span

(* The filter runs for the whole note or not at all: a filter switched in
   or out mid-note would jump from the sample's level to the filter's.
   It runs when the zone shuts it or moves it, or when a controller could
   do either later. *)
let filter_gens = [ G.gen_filter_fc; G.gen_filter_q; G.gen_mod_lfo_to_fc; G.gen_mod_env_to_fc ]

let wants_filter t =
  t.eff.(G.gen_filter_fc) < max_fc * q8
  || t.eff.(G.gen_filter_q) > 0
  || t.eff.(G.gen_mod_lfo_to_fc) <> 0
  || t.eff.(G.gen_mod_env_to_fc) <> 0
  || List.exists (fun m -> Midi_sf2_mod.varies m && List.mem (Midi_sf2_mod.dest m) filter_gens) t.mods

(* ---------- one block ---------- *)

let control t =
  let menv = E.Mod.level_q16 t.menv in
  let mlfo = E.Lfo.value_q16 t.mlfo and vlfo = E.Lfo.value_q16 t.vlfo in
  let cents =
    t.pitch
    + wide vlfo t.eff.(G.gen_vib_lfo_to_pitch)
    + wide mlfo t.eff.(G.gen_mod_lfo_to_pitch)
    + wide menv t.eff.(G.gen_mod_env_to_pitch)
  in
  let cents = clamp (-max_pitch_cents * q8) (max_pitch_cents * q8) cents in
  t.step <- t.sample_rate * Midi_tables.ratio_q32 ~cents_q8:cents / (t.rate lsl (32 - point_bits));
  if t.filtered then set_filter t;
  let atten = max 0 t.eff.(G.gen_attenuation) - wide mlfo t.eff.(G.gen_mod_lfo_to_volume) in
  let gain = (E.Vol.gain_q30 t.vol * Midi_tables.gain_q30 ~cb_q8:atten) asr q30_bits in
  t.amp <- t.target;
  t.target <- gain;
  t.amp_step <- (gain - t.amp) / block;
  t.left_in_block <- block

let advance_controls t =
  E.Vol.advance t.vol block;
  E.Mod.advance t.menv block;
  E.Lfo.advance t.mlfo block;
  E.Lfo.advance t.vlfo block;
  if E.Vol.finished t.vol && t.target = 0 then t.active <- false else control t

(* ---------- starting ---------- *)

type start = {
  sample : G.sample;
  gens : int array;
  mods : Midi_sf2_mod.t list;
  channel : int;
  key : int;
  velocity : int;
  order : int;
}

let samples (t : t) tc ~max_tc = Midi_tables.samples_of_timecents ~rate:t.rate (clamp min_tc max_tc tc)

let start_envelopes (t : t) =
  let g = unit_of t in
  let by_key gen per_key = g gen + (g per_key * (key_centre - t.key_eff)) in
  let d = G.gen_vol_env_delay in
  E.Vol.start t.vol
    ~delay:(samples t (g d) ~max_tc:max_delay_tc)
    ~attack:(samples t (g (d + 1)) ~max_tc:max_time_tc)
    ~hold:(samples t (by_key (d + 2) (d + 6)) ~max_tc:max_delay_tc)
    ~decay:(samples t (by_key (d + 3) (d + 7)) ~max_tc:max_time_tc)
    ~sustain_cb:(clamp 0 max_sustain_cb (g (d + 4)))
    ~release:(samples t (g (d + 5)) ~max_tc:max_time_tc);
  let m = G.gen_mod_env_delay in
  E.Mod.start t.menv
    ~delay:(samples t (g m) ~max_tc:max_delay_tc)
    ~attack:(samples t (g (m + 1)) ~max_tc:max_time_tc)
    ~hold:(samples t (by_key (m + 2) (m + 6)) ~max_tc:max_delay_tc)
    ~decay:(samples t (by_key (m + 3) (m + 7)) ~max_tc:max_time_tc)
    ~sustain_q16:(q16 - (clamp 0 max_mod_sustain (g (m + 4)) * q16 / max_mod_sustain))
    ~release:(samples t (g (m + 5)) ~max_tc:max_time_tc);
  let lfo l ~delay ~freq =
    E.Lfo.start l ~delay:(samples t (g delay) ~max_tc:max_delay_tc)
      ~step_q32:
        (E.turns_q32 ~rate:t.rate
           ~cents_q8:(clamp (min_lfo_cents * q8) (max_lfo_cents * q8) t.eff.(freq)))
  in
  lfo t.mlfo ~delay:G.gen_mod_lfo_delay ~freq:G.gen_mod_lfo_freq;
  lfo t.vlfo ~delay:G.gen_vib_lfo_delay ~freq:G.gen_vib_lfo_freq

(* The sample's points with the zone's offsets (8.1.2: 0-4, 12, 45, 50).
   Without a usable range the voice is silent; without a usable loop it
   plays once. *)
let place (t : t) (s : G.sample) =
  let g i = t.gens.(i) in
  let last = G.points t.bank in
  let first = clamp 0 last (s.start + g G.gen_start_offset + (coarse_unit * g G.gen_start_coarse)) in
  let stop = clamp first last (s.end_ + g G.gen_end_offset + (coarse_unit * g G.gen_end_coarse)) in
  let ls = s.loop_start + g G.gen_loop_start_offset + (coarse_unit * g G.gen_loop_start_coarse) in
  let le = s.loop_end + g G.gen_loop_end_offset + (coarse_unit * g G.gen_loop_end_coarse) in
  t.first <- first;
  t.stop <- stop;
  t.loop_start <- ls;
  t.loop_end <- le;
  let loop_ok = first <= ls && ls < le && le <= stop in
  t.loop <-
    (match g G.gen_sample_modes land 3 with
     | 1 when loop_ok -> Loop
     | 3 when loop_ok -> Loop_until_release
     | _ -> No_loop);
  t.pos <- first lsl point_bits;
  first < stop

let start (t : t) (st : start) ch =
  Array.blit st.gens 0 t.gens 0 G.gen_count;
  t.mods <- st.mods;
  t.channel <- st.channel;
  t.key <- st.key;
  t.order <- st.order;
  t.held <- false;
  let forced g = t.gens.(g) in
  t.key_eff <- (if forced G.gen_keynum >= 0 then clamp 0 127 (forced G.gen_keynum) else st.key);
  t.vel_eff <- (if forced G.gen_velocity >= 1 then clamp 1 127 (forced G.gen_velocity) else st.velocity);
  t.excl <- forced G.gen_exclusive_class;
  t.sample_rate <- st.sample.rate;
  t.root <- (if forced G.gen_root_key >= 0 then clamp 0 127 (forced G.gen_root_key) else st.sample.root);
  t.correction <- st.sample.correction;
  t.amp <- 0;
  t.target <- 0;
  if place t st.sample then begin
    t.active <- true;
    modulate t ch;
    t.filtered <- wants_filter t;
    Midi_svf.reset t.filter;
    start_envelopes t;
    control t
  end
  else t.active <- false

let update (t : t) ch = if t.active then modulate t ch

let release (t : t) =
  t.held <- false;
  E.Vol.release t.vol;
  E.Mod.release t.menv

let hold (t : t) = t.held <- true

let stop_fast (t : t) =
  E.Vol.set_release t.vol (Midi_tables.samples_of_timecents ~rate:t.rate min_tc);
  release t

let silence (t : t) = t.active <- false

(* ---------- one sample ---------- *)

let looping (t : t) =
  match t.loop with
  | Loop -> true
  | Loop_until_release -> not (E.Vol.releasing t.vol)
  | No_loop -> false

(* a point at or past the loop end, folded back into the loop *)
let fold (t : t) j = t.loop_start + ((j - t.loop_start) mod (t.loop_end - t.loop_start))

let point (t : t) j =
  let j = if j >= t.loop_end && looping t then fold t j else j in
  if j < t.first then G.point t.bank t.first else if j >= t.stop then 0 else G.point t.bank j

let interpolate (t : t) =
  let i = t.pos asr point_bits in
  let w = weights.((t.pos lsr frac8_shift) land (steps - 1)) in
  ((w.(0) * point t (i - 1)) + (w.(1) * point t i) + (w.(2) * point t (i + 1)) + (w.(3) * point t (i + 2)))
  asr q15_bits

let move (t : t) =
  t.pos <- t.pos + t.step;
  let i = t.pos asr point_bits in
  if looping t then begin
    if i >= t.loop_end then
      t.pos <- (fold t i lsl point_bits) lor (t.pos land ((1 lsl point_bits) - 1))
  end
  else if i >= t.stop then t.active <- false

let render (t : t) ~left ~right =
  if t.active then begin
    let x = interpolate t in
    let y = if t.filtered then Midi_svf.run t.filter x else x in
    let level = (y * t.amp) asr q30_bits in
    let r = (level * t.to_right) asr q15_bits in
    right := !right + r;
    left := !left + (level - r);
    t.amp <- t.amp + t.amp_step;
    move t;
    t.left_in_block <- t.left_in_block - 1;
    if t.active && t.left_in_block = 0 then advance_controls t
  end
