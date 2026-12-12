(* Timbre bytes for the tests, laid out as the MT-32 manual gives them:
   14 common bytes, then four partials of 58. A partial's fields by
   offset: WG 0-7, pitch envelope 8-19, pitch LFO 20-22, TVF 23-40,
   TVA 41-57. *)

module N = Midi_mt32_note

let coarse = 0
let fine = 1
let pitch_keyfollow = 2
let bender = 3
let waveform = 4
let pcm_wave = 5
let pulse_width = 6
let pulse_velocity = 7
let penv_depth = 8
let penv_velocity = 9
let penv_time_keyfollow = 10
let penv_time i = 11 + i (* 0-3 *)
let penv_level i = 15 + i (* 0-4 *)
let lfo_rate = 20
let lfo_depth = 21
let lfo_modulation = 22
let cutoff = 23
let resonance = 24
let tvf_keyfollow = 25
let tvf_bias_point = 26
let tvf_bias_level = 27
let tvf_depth = 28
let tvf_velocity = 29
let tvf_depth_keyfollow = 30
let tvf_time_keyfollow = 31
let tvf_time i = 32 + i (* 0-4 *)
let tvf_level i = 37 + i (* 0-3 *)
let level = 41
let tva_velocity = 42
let bias_point1 = 43
let bias_level1 = 44
let bias_point2 = 45
let bias_level2 = 46
let tva_time_keyfollow = 47
let tva_time_velocity = 48
let tva_time i = 49 + i (* 0-4 *)
let tva_level i = 54 + i (* 0-3 *)

(* A plain partial: middle C square at full level, no envelopes moving
   anything, no bias, no velocity *)
let plain =
  [
    (coarse, 36); (fine, 50); (pitch_keyfollow, 11); (bender, 1); (pulse_velocity, 7);
    (penv_level 0, 50); (penv_level 1, 50); (penv_level 2, 50); (penv_level 3, 50); (penv_level 4, 50);
    (cutoff, 50); (tvf_keyfollow, 3); (tvf_bias_level, 7);
    (level, 100); (tva_velocity, 50); (bias_level1, 12); (bias_level2, 12);
    (tva_level 0, 100); (tva_level 1, 100); (tva_level 2, 100); (tva_level 3, 100);
  ]

(* The bytes of a timbre whose four partials are [plain] then [fields] *)
let bytes ?(structure = 0) ?(plays = 0x0F) ?(sustains = true) fields =
  let b = Bytes.make Midi_mt32_timbre.size '\000' in
  Bytes.blit_string "TEST TONE " 0 b 0 10;
  Bytes.set_uint8 b 10 structure;
  Bytes.set_uint8 b 11 structure;
  Bytes.set_uint8 b 12 plays;
  Bytes.set_uint8 b 13 (if sustains then 0 else 1);
  for p = 0 to 3 do
    List.iter (fun (o, v) -> Bytes.set_uint8 b (14 + (p * 58) + o) v) (plain @ fields)
  done;
  Bytes.to_string b

let partial fields = (Midi_mt32_timbre.parse (bytes fields) 0).partials.(0)
let system () = { N.master_volume = 100; master_tune = 0 }
let part () = { N.volume = 100; expression = 100; modulation = 0; bend = 0 }

let note ?(key = 60) ?(velocity = 64) ?(sustains = true) ?(ring_slave = false) ?rhythm_level ?pcm ?(fine_tune = 50)
    ?(part = part ()) ?(system = system ()) fields =
  { N.key; velocity; sustains; partial = partial fields; pcm; rhythm_level; ring_slave; fine_tune; part; system }
