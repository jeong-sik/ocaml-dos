(* A timbre read from its bytes, and what a note's key does to a bias
   point and an envelope time. *)

open Mt32_fixture
module P = Midi_mt32_timbre
module B = Mt32_timbre_builder

(* Every partial field at its offset with its top, and a value in range
   that differs from its neighbours', so a swap of two fields shows *)
let layout : (string * int * int * int * (P.partial -> int)) list =
  [
    ("coarse", B.coarse, 40, 96, fun (p : P.partial) -> p.wg.coarse);
    ("fine", B.fine, 23, 100, fun (p : P.partial) -> p.wg.fine);
    ("pitch keyfollow", B.pitch_keyfollow, 9, 16, fun (p : P.partial) -> p.wg.pitch_keyfollow);
    ("bender", B.bender, 0, 1, fun (p : P.partial) -> Bool.to_int p.wg.bender);
    ("waveform", B.waveform, 2, 3, fun (p : P.partial) -> p.wg.waveform);
    ("pcm wave", B.pcm_wave, 77, 127, fun (p : P.partial) -> p.wg.pcm_wave);
    ("pulse width", B.pulse_width, 61, 100, fun (p : P.partial) -> p.wg.pulse_width);
    ("pulse velocity", B.pulse_velocity, 12, 14, fun (p : P.partial) -> p.wg.pulse_velocity);
    ("pitch depth", B.penv_depth, 6, 10, fun (p : P.partial) -> p.pitch_env.depth);
    ("pitch velocity", B.penv_velocity, 2, 3, fun (p : P.partial) -> p.pitch_env.velocity);
    ("pitch time keyfollow", B.penv_time_keyfollow, 3, 4, fun (p : P.partial) -> p.pitch_env.time_keyfollow);
    ("lfo rate", B.lfo_rate, 41, 100, fun (p : P.partial) -> p.pitch_lfo.rate);
    ("lfo depth", B.lfo_depth, 42, 100, fun (p : P.partial) -> p.pitch_lfo.lfo_depth);
    ("lfo modulation", B.lfo_modulation, 43, 100, fun (p : P.partial) -> p.pitch_lfo.modulation);
    ("cutoff", B.cutoff, 51, 100, fun (p : P.partial) -> p.tvf.cutoff);
    ("resonance", B.resonance, 17, 30, fun (p : P.partial) -> p.tvf.resonance);
    ("tvf keyfollow", B.tvf_keyfollow, 13, 16, fun (p : P.partial) -> p.tvf.keyfollow);
    ("tvf bias point", B.tvf_bias_point, 99, 127, fun (p : P.partial) -> p.tvf.bias_point);
    ("tvf bias level", B.tvf_bias_level, 4, 14, fun (p : P.partial) -> p.tvf.bias_level);
    ("tvf depth", B.tvf_depth, 52, 100, fun (p : P.partial) -> p.tvf.env_depth);
    ("tvf velocity", B.tvf_velocity, 53, 100, fun (p : P.partial) -> p.tvf.env_velocity);
    ("tvf depth keyfollow", B.tvf_depth_keyfollow, 1, 4, fun (p : P.partial) -> p.tvf.depth_keyfollow);
    ("tvf time keyfollow", B.tvf_time_keyfollow, 2, 4, fun (p : P.partial) -> p.tvf.time_keyfollow);
    ("tva level", B.level, 81, 100, fun (p : P.partial) -> p.tva.level);
    ("tva velocity", B.tva_velocity, 82, 100, fun (p : P.partial) -> p.tva.tva_velocity);
    ("bias point 1", B.bias_point1, 98, 127, fun (p : P.partial) -> p.tva.bias_point1);
    ("bias level 1", B.bias_level1, 5, 12, fun (p : P.partial) -> p.tva.bias_level1);
    ("bias point 2", B.bias_point2, 97, 127, fun (p : P.partial) -> p.tva.bias_point2);
    ("bias level 2", B.bias_level2, 6, 12, fun (p : P.partial) -> p.tva.bias_level2);
    ("tva time keyfollow", B.tva_time_keyfollow, 3, 4, fun (p : P.partial) -> p.tva.tva_time_keyfollow);
    ("tva time velocity", B.tva_time_velocity, 1, 4, fun (p : P.partial) -> p.tva.time_velocity);
  ]
  @ List.init 4 (fun i -> ("pitch time", B.penv_time i, 21 + i, 100, fun (p : P.partial) -> p.pitch_env.times.(i)))
  @ List.init 5 (fun i -> ("pitch level", B.penv_level i, 31 + i, 100, fun (p : P.partial) -> p.pitch_env.levels.(i)))
  @ List.init 5 (fun i -> ("tvf time", B.tvf_time i, 61 + i, 100, fun (p : P.partial) -> p.tvf.tvf_times.(i)))
  @ List.init 4 (fun i -> ("tvf level", B.tvf_level i, 71 + i, 100, fun (p : P.partial) -> p.tvf.tvf_levels.(i)))
  @ List.init 5 (fun i -> ("tva time", B.tva_time i, 85 + i, 100, fun (p : P.partial) -> p.tva.tva_times.(i)))
  @ List.init 4 (fun i -> ("tva level", B.tva_level i, 91 + i, 100, fun (p : P.partial) -> p.tva.tva_levels.(i)))

let test_timbre () =
  checki "the layout names every byte of a partial" (List.length layout) P.partial_size;
  checki "each offset once"
    (List.length (List.sort_uniq compare (List.map (fun (_, o, _, _, _) -> o) layout)))
    P.partial_size;
  let p = B.partial (List.map (fun (_, o, v, _, _) -> (o, v)) layout) in
  List.iter (fun (name, o, v, _, get) -> checki (Printf.sprintf "%s at %d" name o) (get p) v) layout;
  let p = B.partial (List.map (fun (_, o, _, _, _) -> (o, 255)) layout) in
  List.iter (fun (name, _, _, top, get) -> checki (Printf.sprintf "%s at 255 reads its top" name) (get p) top) layout;
  let fields = [ (B.coarse, 200); (B.resonance, 255); (B.tva_time 4, 77); (B.penv_level 4, 99); (B.lfo_modulation, 33) ] in
  let t = P.parse ("xx" ^ B.bytes ~structure:1 ~plays:0x05 ~sustains:false fields) 2 in
  let p = t.partials.(3) in
  checks "name" t.name "TEST TONE ";
  checkl "the fourth partial, past-range bytes read as the top"
    [ p.wg.coarse; p.tvf.resonance; p.tva.tva_times.(4); p.pitch_env.levels.(4); p.pitch_lfo.modulation ]
    [ 96; 30; 77; 99; 33 ];
  checki "pitch velocity past 3" (B.partial [ (B.penv_velocity, 9) ]).pitch_env.velocity 3;
  checkl "plays partials 1 and 3" (Array.to_list (Array.map Bool.to_int t.plays)) [ 1; 0; 1; 0 ];
  check "no sustain" (not t.sustains);
  check "structure 2: ring and the first" ((fst t.pairs).mix = P.Ring_and_first);
  let pcm_firsts = List.map (fun i -> Bool.to_int (P.structure i).first_pcm) (List.init 13 Fun.id) in
  checkl "structures with a PCM first partial" pcm_firsts [ 0; 0; 1; 1; 0; 1; 1; 0; 1; 0; 1; 0; 1 ];
  check "a structure past 12" (P.structure 200 = P.structure 12);
  check "too short" (try ignore (P.parse (String.make 245 'a') 0); false with Invalid_argument _ -> true)

let test_note () =
  let d point key = Midi_mt32_note.bias_distance ~point key in
  checkl "bias distance" [ d 60 60; d 60 93; d 60 100; d 74 50; d 74 43; d 74 20 ] [ 33; 0; 0; 7; 0; 0 ];
  let k keyfollow key = Midi_mt32_note.key_time ~keyfollow key in
  checkl "key time" [ k 0 108; k 1 108; k 4 108; k 4 12; k 2 59 ] [ 0; 3; 24; -24; -1 ]

let run () =
  test_timbre ();
  test_note ()
