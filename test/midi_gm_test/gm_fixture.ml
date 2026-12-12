(* What the stage 3 tests share: the checks, a bank built by the test
   (Sf2_builder; no sound bank is read from disk), and ways to play it
   and measure the output. Pitches are measured from zero crossings and
   levels from a constant sample, so each check compares the output with
   the specification's arithmetic, not with a recording. *)

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

let checki name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %d want %d\n%!" name got want
  end

(* [got] within [rel] of [want], as a share of [want] *)
let close name got want ~rel =
  if Float.abs (got -. want) > Float.abs want *. rel then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %g want %g (+-%g%%)\n%!" name got want (rel *. 100.)
  end

module B = Sf2_builder
module S = Midi_sf2
module P = Midi_parser

let rate = 49716
let bank_rate = 44100
let level = 16000
let seconds s = Float.to_int (s *. Float.of_int rate)

(* ---------- the bank ---------- *)

let constant v n = Array.make n v
let looped points = B.sample ~loop:(100, Array.length points - 100) points
let const = looped (constant level 2000)
let one = 0 (* the modulator source "no controller": 1 *)

(* a sine of 100 points: 441 Hz at its root key *)
let sine_period = 100
let sine_hz = Float.of_int bank_rate /. Float.of_int sine_period
let sine_points = B.sine ~period:sine_period ~cycles:200 ~amp:level
let sine_sample = B.sample ~loop:(0, sine_period * 200) sine_points

let samples =
  [ looped (constant level 2000);                    (* 0 *)
    sine_sample;                                     (* 1 *)
    looped (constant (-level / 2) 2000);             (* 2 *)
    B.sample (constant level (bank_rate / 10)) ]     (* 3: 0.1 s, no loop *)

let loop_mode = (S.gen_sample_modes, 1)
let zone ?(gens = []) ?mods target = B.zone ~gens ?mods target
let keys lo hi = (S.gen_key_range, lo lor (hi lsl 8))
let vels lo hi = (S.gen_vel_range, lo lor (hi lsl 8))
let vol = S.gen_vol_env_delay (* delay, attack, hold, decay, sustain, release follow *)
let menv = S.gen_mod_env_delay
let one_second = 0 (* timecents *)

let instruments =
  [ { B.i_global = None; i_zones = [ zone ~gens:[ loop_mode ] 0 ] };                       (* 0 constant *)
    { i_global = None; i_zones = [ zone ~gens:[ loop_mode ] 1 ] };                         (* 1 sine *)
    { i_global = None;                                                                     (* 2 drums *)
      i_zones =
        [ zone ~gens:[ keys 36 36; loop_mode ] 2;
          (* the hi-hats release over a second unless cut *)
          zone ~gens:[ keys 42 42; loop_mode; (S.gen_exclusive_class, 1); (vol + 5, one_second) ] 2;
          zone ~gens:[ keys 46 46; loop_mode; (S.gen_exclusive_class, 1); (vol + 5, one_second) ] 2 ] };
    { i_global = None; i_zones = [ zone 3 ] };                                             (* 3 one shot *)
    { i_global = None;                                                                     (* 4 envelope *)
      i_zones =
        [ zone ~gens:[ loop_mode; (vol + 1, -1200); (vol + 3, -1200); (vol + 4, 200); (vol + 5, -1200) ] 0 ] };
    { i_global = None; i_zones = [ zone ~gens:[ loop_mode; (S.gen_filter_fc, 6000) ] 1 ] }; (* 5 filter *)
    { i_global = Some (B.global ~gens:[ loop_mode ] ());                                   (* 6 key split *)
      i_zones = [ zone ~gens:[ keys 0 59 ] 0; zone ~gens:[ keys 60 127 ] 2 ] };
    { i_global = Some (B.global ~gens:[ loop_mode ] ());                                   (* 7 velocity split *)
      i_zones = [ zone ~gens:[ vels 0 63 ] 0; zone ~gens:[ vels 64 127 ] 2 ] } ]

let preset ?(bank = 0) ?global ?(gens = []) program inst =
  { B.bank; program; p_global = Option.map (fun gens -> B.global ~gens ()) global; p_zones = [ zone ~gens inst ] }

let presets =
  [ preset 0 0; preset 1 1; preset ~bank:128 0 2; preset 2 3; preset 3 4; preset 4 5;
    preset ~global:[ (S.gen_attenuation, 200) ] 5 0;        (* 20 dB below program 0 *)
    preset ~gens:[ (S.gen_sample_modes, 0) ] 6 0;           (* a preset may not set the loop *)
    preset 7 6; preset 8 7;
    preset ~bank:8 1 0 ]                                    (* bank 8 program 1: the constant *)

let parse_or_fail file =
  match S.parse file with
  | Ok b -> b
  | Error e -> failwith ("a test bank does not parse: " ^ e)

let file = B.build samples instruments presets
let bank = parse_or_fail file

(* A bank of one preset (bank 0, program 0) of one zone, playing one
   instrument zone of [sample] in sample mode [modes] (1: looped); the
   instrument zone's generators come first, in the order given. *)
let single ?(sample = sine_sample) ?(modes = 1) ?(igens = []) ?(imods = []) ?iglobal ?(pgens = []) ?(pmods = [])
    ?pglobal () =
  parse_or_fail
    (B.build [ sample ]
       [ { B.i_global = iglobal; i_zones = [ B.zone ~gens:(igens @ [ (S.gen_sample_modes, modes) ]) ~mods:imods 0 ] } ]
       [ { B.bank = 0; program = 0; p_global = pglobal; p_zones = [ B.zone ~gens:pgens ~mods:pmods 0 ] } ])

(* ---------- playing ---------- *)

let device_of b = Midi_gm.create ~rate b
let device () = device_of bank
let ev gm e = Midi_gm.event gm e
let on gm ?(ch = 0) ?(vel = 127) key = ev gm (P.Note_on { channel = ch; key; velocity = vel })
let off gm ?(ch = 0) key = ev gm (P.Note_off { channel = ch; key; velocity = 64 })
let cc gm ?(ch = 0) controller value = ev gm (P.Control { channel = ch; controller; value })
let program gm ?(ch = 0) p = ev gm (P.Program { channel = ch; program = p })
let bend gm ?(ch = 0) value = ev gm (P.Pitch_bend { channel = ch; value })

let render gm n =
  Array.init n (fun _ ->
      Midi_gm.render gm;
      (Midi_gm.left gm, Midi_gm.right gm))

let mono a = Array.map (fun (l, r) -> l + r) a
let last a = a.(Array.length a - 1)
let skip gm n = ignore (render gm n)
let now gm = Float.of_int (last (mono (render gm 1)))

(* the level a note of the constant sample settles at: 16000 through
   CC7's default 100 (40 log10 (100/127) dB, 8.4.5) and the output's
   12 dB of headroom *)
let cc7_db v = 40. *. Float.log10 (Float.of_int v /. 127.)
let headroom = 4.
let settled = Float.of_int level *. Float.pow 10. (cc7_db 100 /. 20.) /. headroom
let db x = Float.pow 10. (x /. 20.)

let steady_level ?(b = bank) ?(ch = 0) ?(vel = 127) ?(prog = 0) ?(s = 0.05) key =
  let gm = device_of b in
  program gm ~ch prog;
  on gm ~ch ~vel key;
  skip gm (seconds s);
  now gm

(* rising zero crossings, placed between samples by a straight line *)
let crossings a =
  let c = ref [] in
  for i = 1 to Array.length a - 1 do
    if a.(i - 1) < 0 && a.(i) >= 0 then
      c := (Float.of_int (i - 1) +. (Float.of_int (-a.(i - 1)) /. Float.of_int (a.(i) - a.(i - 1)))) :: !c
  done;
  Array.of_list (List.rev !c)

let frequency a =
  let c = crossings a in
  let n = Array.length c in
  if n < 2 then 0. else Float.of_int (n - 1) *. Float.of_int rate /. (c.(n - 1) -. c.(0))

(* the highest and lowest frequency of single cycles *)
let swing a =
  let c = crossings a in
  let hz = Array.init (Array.length c - 1) (fun i -> Float.of_int rate /. (c.(i + 1) -. c.(i))) in
  (Array.fold_left Float.max 0. hz, Array.fold_left Float.min infinity hz)

let pitch ?(b = bank) ?(setup = fun _ -> ()) ?(prog = 1) key =
  let gm = device_of b in
  program gm prog;
  setup gm;
  on gm key;
  skip gm (seconds 0.02);
  frequency (mono (render gm (seconds 0.5)))

let rms a =
  Float.sqrt (Array.fold_left (fun s v -> s +. (Float.of_int v *. Float.of_int v)) 0. a /. Float.of_int (Array.length a))

let peak a = Array.fold_left (fun m v -> max m (abs v)) 0 a

let refused name s = check name (match S.parse s with Error _ -> true | Ok _ -> false)
