(* RFC 0006 stage 5: the OPL2's synthesizer on its own, sample by sample.
   A sine's frequency from F-number and block, envelope times against the
   YM3812 Application Manual's Table 3-6, the same samples for the same
   writes, the five drums of rhythm mode, a held key not sounding in a new
   synthesizer, and ymfm's samples for the same writes (Ymfm_reference). *)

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

module S = Dos_opl_synth

let synth ?(tick = 0) writes =
  let regs = Dos_opl.create () in
  let s = S.create regs ~tick in
  let write (r, v) = Dos_opl.write regs r v; S.written s r in
  List.iter write writes;
  (s, write)

(* an OPL2's one output *)
let run s n =
  Array.init n (fun _ ->
      S.sample s;
      fst (S.output s))

(* ---------- tables ---------- *)

let test_tables () =
  checki "log-sin at 0" (Dos_opl_tables.log_sin 0) 2137;
  checki "log-sin at 255" (Dos_opl_tables.log_sin 255) 0;
  let falls = ref true in
  for i = 1 to 255 do
    if Dos_opl_tables.log_sin i > Dos_opl_tables.log_sin (i - 1) then falls := false
  done;
  check "log-sin never rises" !falls;
  checki "full scale" (Dos_opl_tables.exp_out 0 ~negative:false) 4084;
  checki "full scale negated" (Dos_opl_tables.exp_out 0 ~negative:true) (-4084);
  checki "256 halves" (Dos_opl_tables.exp_out 256 ~negative:false) 2042;
  checki "a shift of 13 is silence" (Dos_opl_tables.exp_out 3328 ~negative:true) 0;
  (* Table 3-5, block 7: F-number top bits 3 is 13.875 dB, 15 is 21 dB;
     block 4 top bits 2 is 3 dB below block 7's 12 dB... *)
  checki "KSL block 7, F 3" (Dos_opl_tables.key_scale_level ~block:7 ~fnum:(3 lsl 6)) 74;
  checki "KSL block 7, F 15" (Dos_opl_tables.key_scale_level ~block:7 ~fnum:(15 lsl 6)) 112;
  checki "KSL block 4, F 2" (Dos_opl_tables.key_scale_level ~block:4 ~fnum:(2 lsl 6)) 16;
  checki "KSL block 1, F 15" (Dos_opl_tables.key_scale_level ~block:1 ~fnum:(15 lsl 6)) 16;
  checki "KSL block 0 is 0" (Dos_opl_tables.key_scale_level ~block:0 ~fnum:(15 lsl 6)) 0

(* ---------- one operator ---------- *)

(* Channel 0's first operator alone: additive connection, sine, full
   volume, instant attack, held. The second operator never attacks (AR
   0), so it stays silent. *)
let one_operator ?(mult = 1) ~fnum ~block () =
  [ (0x20, 0x20 lor mult); (0x40, 0x00); (0x60, 0xF0); (0x80, 0x00); (0xC0, 0x01);
    (0xA0, fnum land 0xFF); (0xB0, 0x20 lor (block lsl 2) lor (fnum lsr 8)) ]

let crossings s =
  let c = ref 0 in
  for i = 1 to Array.length s - 1 do
    if s.(i - 1) < 0 <> (s.(i) < 0) then incr c
  done;
  !c

(* Over 2^16 samples a tone of F-number x 49716 / 2^(20 - block) Hz
   crosses zero 2 x fnum x 2^16 / 2^(20 - block) times. *)
let window = 1 lsl 16
let settle = 16

let test_frequency () =
  List.iter
    (fun (fnum, block, mult2) ->
      let mult = match mult2 with 1 -> 0 | m -> m / 2 in
      let s, _ = synth (one_operator ~mult ~fnum ~block ()) in
      ignore (run s settle);
      let got = crossings (run s window) in
      (* 2 * fnum * 2^16 / 2^(20 - block) * mult2 / 2 *)
      let want = fnum * mult2 * (1 lsl block) * window / (1 lsl 20) in
      check
        (Printf.sprintf "fnum %d block %d mult %d/2: %d crossings, want %d +-1" fnum block mult2 got want)
        (abs (got - want) <= 1))
    [ (0x244, 4, 2); (0x16B, 2, 2); (0x2AE, 5, 2); (0x3FF, 7, 2); (0x100, 0, 2); (0x244, 4, 4);
      (0x244, 4, 1); (0x244, 4, 30) ]

(* ---------- tremolo and vibrato ---------- *)

(* One operator with 20h bits 7 (tremolo) and 6 (vibrato) as given, and
   BDh's depth bits. The LFOs run from sample 0. *)
let lfo_tone ~mode ~depth ~fnum ~block =
  one_operator ~fnum ~block () @ [ (0x20, mode lor 0x21); (0xBD, depth) ]

let tremolo_bit = 0x80
let vibrato_bit = 0x40
let deep_am = 0x80
let deep_vib = 0x40

(* Tremolo: a triangle over 210 x 64 samples, 26 envelope steps deep
   (4.875 dB) with BDh bit 7, 6 steps (1.125 dB) without. The level is
   the largest sample of each 256, over two triangles. *)
let tremolo_db ~mode ~depth =
  let s, _ = synth (lfo_tone ~mode ~depth ~fnum:0x244 ~block:4) in
  ignore (run s settle);
  let a = run s (2 * 210 * 64) in
  let peaks =
    Array.init (Array.length a / 256) (fun w ->
        Array.fold_left (fun m v -> max m (abs v)) 0 (Array.sub a (w * 256) 256))
  in
  let top = Array.fold_left max 0 peaks and bottom = Array.fold_left min max_int peaks in
  20. *. Float.log10 (float_of_int top /. float_of_int bottom)

(* Vibrato: the F-number moves by its top three bits over 8 positions of
   1024 samples (0, 1/2, 1, 1/2 up, then down), halved again without
   BDh bit 6. F-number 380h, block 7 (5438 Hz) moves by 3, 7, 3 (1, 3, 1
   shallow): its zero crossings in positions 1-3 outnumber those in 5-7
   by 2 x 5438 Hz x 3072 / 49716 x 2 x 13/3/896 (shallow 5/3/896) a
   period. Eight periods: about 52, 20 shallow; each window's count is
   whole, so the sums come out a few off (56 and 24). *)
let vibrato_shift ~mode ~depth =
  let s, _ = synth (lfo_tone ~mode ~depth ~fnum:0x380 ~block:7) in
  let periods = 8 and period = 8192 and position = 1024 in
  let a = run s (periods * period) in
  let count from = crossings (Array.sub a from (3 * position)) in
  let d = ref 0 in
  for p = 0 to periods - 1 do
    d := !d + count ((p * period) + position) - count ((p * period) + (5 * position))
  done;
  !d

let test_lfo () =
  let db = tremolo_db ~mode:tremolo_bit ~depth:deep_am in
  check (Printf.sprintf "deep tremolo: %.2f dB, want 4.875" db) (db > 4.3 && db < 5.4);
  let db = tremolo_db ~mode:tremolo_bit ~depth:0 in
  check (Printf.sprintf "shallow tremolo: %.2f dB, want 1.125" db) (db > 0.8 && db < 1.5);
  let db = tremolo_db ~mode:0 ~depth:deep_am in
  check (Printf.sprintf "no tremolo bit: %.2f dB" db) (db < 0.2);
  let d = vibrato_shift ~mode:vibrato_bit ~depth:deep_vib in
  check (Printf.sprintf "deep vibrato: %d crossings up, want about 52" d) (d >= 44 && d <= 62);
  let d = vibrato_shift ~mode:vibrato_bit ~depth:0 in
  check (Printf.sprintf "shallow vibrato: %d crossings up, want about 20" d) (d >= 12 && d <= 28);
  let d = vibrato_shift ~mode:0 ~depth:deep_vib in
  check (Printf.sprintf "no vibrato bit: %d crossings up" d) (abs d <= 3)

(* ---------- envelope times (Table 3-6) ---------- *)

(* The manual counts at 3.6 MHz: 50000 samples a second, so a time in ms
   is 50 samples a ms. Its decay times are those of 480 envelope steps
   (2.40 ms at rate 60 is 120 samples of 4 steps; every row agrees); the
   attack runs from silence to 0. *)
let samples_per_ms = 50.
let decay_steps = 480

(* Rate after key scaling, from AR or DR, KSR 1, block and F-number bit 9
   (NOTE SEL 0): key scaling number 2 * block + bit 9 is added whole. *)
let rate_setup ~r ~lo =
  let block = lo / 2 and bit9 = lo land 1 in
  ((r * 4) + lo, block, bit9 lsl 9)

(* the longest wait between two moves of the envelope at [rate] *)
let step_samples rate = if rate lsr 2 >= 13 then 1 else 1 lsl (13 - (rate lsr 2))

let envelope_case ~attack ~r ~lo =
  let rate, block, fnum = rate_setup ~r ~lo in
  let ad = if attack then (r lsl 4) lor 0 else 0xF0 lor r in
  let writes =
    [ (0x20, 0x31) (* held, KSR, MULT 1 *); (0x40, 0x00); (0x60, ad); (0x80, 0xF0) (* SL 15 *);
      (0xC0, 0x01); (0xA0, fnum land 0xFF); (0xB0, 0x20 lor (block lsl 2) lor (fnum lsr 8)) ]
  in
  (rate, writes)

(* -1 for no channel fails every check that reads it *)
let env s = Option.value ~default:(-1) (S.envelope s ~channel:0 S.Modulator)

let count_until s f limit =
  let n = ref 0 in
  while (not (f (env s))) && !n < limit do
    S.sample s;
    incr n
  done;
  !n

let test_envelope_times () =
  let attack =
    [ (1, 0, 2826.24); (3, 0, 706.56); (6, 0, 88.32); (9, 1, 8.80); (10, 2, 3.68); (11, 3, 1.56);
      (12, 0, 1.40); (13, 0, 0.70); (13, 1, 0.56); (14, 0, 0.38); (14, 3, 0.20) ]
  and decay =
    [ (1, 0, 39280.64); (3, 0, 9820.16); (6, 0, 1227.52); (9, 1, 122.72); (10, 2, 51.12);
      (11, 3, 21.92); (12, 0, 19.20); (13, 0, 9.60); (13, 1, 7.68); (14, 0, 4.80); (14, 3, 2.74);
      (15, 0, 2.40) ]
  in
  let limit = 3_000_000 in
  List.iter
    (fun (r, lo, ms) ->
      let rate, writes = envelope_case ~attack:true ~r ~lo in
      let s, _ = synth writes in
      let got = count_until s (fun e -> e = 0) limit in
      let want = Float.to_int (Float.round (ms *. samples_per_ms)) in
      check
        (Printf.sprintf "attack rate %d: %d samples, Table 3-6 %d +- %d" rate got want (step_samples rate))
        (abs (got - want) <= step_samples rate))
    attack;
  List.iter
    (fun (r, lo, ms) ->
      let rate, writes = envelope_case ~attack:false ~r ~lo in
      let s, _ = synth writes in
      (* AR 15 reaches 0 at the first sample *)
      ignore (count_until s (fun e -> e = 0) 2);
      let got = count_until s (fun e -> e >= decay_steps) limit in
      let want = Float.to_int (Float.round (ms *. samples_per_ms)) in
      check
        (Printf.sprintf "decay rate %d: %d samples, Table 3-6 %d +- %d" rate got want (step_samples rate))
        (abs (got - want) <= step_samples rate))
    decay;
  (* rate 60 and up: no attack time at all *)
  let _, writes = envelope_case ~attack:true ~r:15 ~lo:0 in
  let s, _ = synth writes in
  checki "attack rate 60: full after one sample" (count_until s (fun e -> e = 0) 10) 1;
  (* AR 0: the envelope never moves *)
  let _, writes = envelope_case ~attack:true ~r:0 ~lo:0 in
  let s, _ = synth writes in
  ignore (run s 10000);
  checki "attack rate 0 stays silent" (env s) 511;
  check "no channel 9" (S.envelope s ~channel:9 S.Carrier = None);
  check "no channel -1" (S.envelope s ~channel:(-1) S.Modulator = None);
  check "channel 8's envelope" (S.envelope s ~channel:8 S.Carrier = Some 511)

(* NOTE SEL (08h bit 6) moves the split of rate key scaling from F-number
   bit 9 to bit 8, the reverse of the manual's figure (3-1-3) and as the
   chip does it: block 0 and F-number 100h make key scaling number 0
   without it and 1 with it. ymfm's attack at block 7 moves the same
   way. *)
let test_note_select () =
  let time nts =
    let s, _ =
      synth
        [ (0x08, if nts then 0x40 else 0); (0x20, 0x31); (0x60, 0x10); (0x80, 0xF0); (0xC0, 0x01);
          (0xA0, 0x00); (0xB0, 0x21) ]
    in
    count_until s (fun e -> e = 0) 1_000_000
  in
  let bit9 = time false and bit8 = time true in
  (* rate 4 against rate 5: Table 3-6 2826.24 ms and 2252.80 ms *)
  check (Printf.sprintf "NOTE SEL 0: rate 4's attack (%d)" bit9) (abs (bit9 - 141312) <= step_samples 4);
  check (Printf.sprintf "NOTE SEL 1: rate 5's attack (%d)" bit8) (abs (bit8 - 112640) <= step_samples 5)

(* ---------- the same writes, the same samples ---------- *)

let song =
  one_operator ~fnum:0x244 ~block:4 ()
  @ [ (0x23, 0x01); (0x43, 0x10); (0x63, 0xF4); (0x83, 0x77); (0xC0, 0x0A); (0xBD, 0xC0); (0x20, 0xE1) ]

let test_repeat () =
  let play () =
    let s, write = synth song in
    let a = run s 3000 in
    write (0xB0, 0x11);
    let b = run s 3000 in
    write (0xA1, 0x81); write (0xB1, 0x2D);
    Array.append a (Array.append b (run s 3000))
  in
  let first = play () and second = play () in
  check "same writes, same samples" (first = second);
  check "the song sounds" (Array.exists (fun v -> abs v > 1000) first)

(* ---------- rhythm mode ---------- *)

(* Channels 6-8: every operator held at full volume, instant attack. *)
let drum_voices =
  List.concat_map
    (fun off -> [ (0x20 + off, 0x21); (0x40 + off, 0x00); (0x60 + off, 0xF0); (0x80 + off, 0x0F) ])
    [ 0x10; 0x11; 0x12; 0x13; 0x14; 0x15 ]
  @ [ (0xA6, 0x58); (0xB6, 0x09); (0xA7, 0x58); (0xB7, 0x09); (0xA8, 0x58); (0xB8, 0x09) ]

let rms s =
  let sum = Array.fold_left (fun acc v -> acc +. (float_of_int v *. float_of_int v)) 0. s in
  sqrt (sum /. float_of_int (Array.length s))

let test_rhythm () =
  List.iter
    (fun (name, bit) ->
      let s, _ = synth (drum_voices @ [ (0xBD, 0x20 lor bit) ]) in
      let r = rms (run s 4096) in
      check (Printf.sprintf "%s sounds (rms %.0f)" name r) (r > 1000.);
      (* the same bit without rhythm mode is nothing *)
      let s, _ = synth (drum_voices @ [ (0xBD, bit) ]) in
      check (name ^ " bit without rhythm mode is silent") (Array.for_all (fun v -> v = 0) (run s 4096)))
    [ ("bass drum", 0x10); ("snare", 0x08); ("tom", 0x04); ("cymbal", 0x02); ("hi-hat", 0x01) ];
  (* rhythm off: channels 6-8 are tones keyed by B6h-B8h *)
  List.iter
    (fun ch ->
      let fnum = 0x200 and block = 3 in
      let s, _ =
        synth
          (drum_voices
          @ [ (0xC0 + ch, 0x01); (0xA0 + ch, fnum land 0xFF); (0xB0 + ch, 0x20 lor (block lsl 2) lor (fnum lsr 8)) ])
      in
      ignore (run s settle);
      let got = crossings (run s window) in
      (* both operators of the channel at the same pitch *)
      let want = fnum * 2 * (1 lsl block) * window / (1 lsl 20) in
      check (Printf.sprintf "channel %d melodic: %d crossings, want %d" ch got want) (abs (got - want) <= 1))
    [ 6; 7; 8 ]

(* Each drum alone: only its own operators can attack (AR 15), the other
   four drums' never do (AR 0). Table 3-9: bass drum 10h and 13h (channel
   6), hi-hat 11h and snare 14h (channel 7), tom 12h and cymbal 15h
   (channel 8). Channel 7 at F-number 200h, block 2: its first operator
   turns 1024 phase units a sample. *)
let drums =
  [ ("bass drum", 0x10, [ 0x10; 0x13 ]); ("hi-hat", 0x01, [ 0x11 ]); ("snare", 0x08, [ 0x14 ]);
    ("tom", 0x04, [ 0x12 ]); ("cymbal", 0x02, [ 0x15 ]) ]

let drum_alone audible =
  List.concat_map
    (fun off ->
      let rates = if List.mem off audible then 0xF0 else 0x00 in
      [ (0x20 + off, 0x21); (0x40 + off, 0x00); (0x60 + off, rates); (0x80 + off, 0x0F) ])
    [ 0x10; 0x11; 0x12; 0x13; 0x14; 0x15 ]
  @ [ (0xA6, 0x58); (0xB6, 0x09); (0xA7, 0x00); (0xB7, 0x0A); (0xA8, 0x58); (0xB8, 0x09) ]

let hh_inc = 1024
let index_shift = 9  (* the top 10 of the phase's 19 bits pick the point *)

(* sign changes between samples that are not 0 *)
let sign_changes s =
  let c = ref 0 and last = ref 0 in
  Array.iter
    (fun v ->
      if v <> 0 then begin
        if !last <> 0 && (v < 0) <> (!last < 0) then incr c;
        last := v
      end)
    s;
  !c

let magnitudes s =
  List.sort_uniq compare (Array.to_list (Array.map abs s))

let test_drums () =
  (* a drum's key bit sounds its own operators and no other drum's *)
  List.iter
    (fun (name, _, ops) ->
      List.iter
        (fun (keyed, bit, _) ->
          let s, _ = synth (drum_alone ops @ [ (0xBD, 0x20 lor bit) ]) in
          let r = rms (run s 4096) in
          if String.equal keyed name then check (Printf.sprintf "%s sounds (rms %.0f)" name r) (r > 1000.)
          else check (Printf.sprintf "the %s's key leaves the %s's operators silent" keyed name) (r = 0.))
        drums)
    drums;
  let alone ops bit =
    let s, _ = synth (drum_alone ops @ [ (0xBD, 0x20 lor bit) ]) in
    ignore (run s settle);
    run s 16384
  in
  (* The snare's phase is 0 or 100h, 200h or 300h: its sign is bit 8 of
     the hi-hat operator's phase, which turns every 256 of 1024 points. *)
  let sd = alone [ 0x14 ] 0x08 in
  let want = Array.length sd * hh_inc / (1 lsl index_shift) / 256 in
  let got = sign_changes sd in
  check (Printf.sprintf "snare follows hi-hat phase bit 8: %d sign changes, want %d +-1" got want)
    (abs (got - want) <= 1);
  (* The cymbal's phase is 100h or 300h: the waveform's peak, full volume
     at every sample (4084 twice, in DAC steps of 16). *)
  let tc = magnitudes (alone [ 0x15 ] 0x02) in
  check
    (Printf.sprintf "cymbal at full volume: %s" (String.concat " " (List.map string_of_int tc)))
    (List.for_all (fun v -> v >= 8160 && v <= 8176) tc);
  (* The hi-hat's phase is D0h or 34h, mirrored by the phase select bit:
     sin 73.3 and 18.5 degrees of full volume. *)
  let hh = magnitudes (alone [ 0x11 ] 0x01) in
  let near level v = abs (v - level) <= level / 100 in
  check
    (Printf.sprintf "hi-hat at two levels: %s" (String.concat " " (List.map string_of_int hh)))
    (List.for_all (fun v -> near 7824 v || near 2584 v) hh
    && List.exists (near 7824) hh && List.exists (near 2584) hh)

(* ---------- a new synthesizer on keyed registers ---------- *)

(* What restoring a snapshot does: the registers come back with the key
   bit set, the synthesizer is new. The note stays silent until the game
   keys it again. *)
let test_held_key () =
  let regs = Dos_opl.create () in
  List.iter (fun (r, v) -> Dos_opl.write regs r v) (one_operator ~fnum:0x244 ~block:4 ());
  let s = S.create regs ~tick:0 in
  check "a held key does not sound" (Array.for_all (fun v -> v = 0) (run s 2000));
  let write (r, v) = Dos_opl.write regs r v; S.written s r in
  write (0xB0, 0x12);   (* key off *)
  write (0xB0, 0x32);   (* key on *)
  check "the next key-on sounds" (Array.exists (fun v -> abs v > 3000) (run s 2000))

(* ---------- when sound starts ---------- *)

(* The envelope's step pattern, both LFOs and the noise run on the chip's
   sample index from cycle 0. A synthesizer started at index [k] makes,
   for what is written from then on, the samples one started at 0 makes
   from [k]. *)
let test_start_time () =
  let vib_trem_slow =
    [ (0x20, 0xE1); (0x40, 0x00); (0x60, 0x80); (0x80, 0x0F); (0xC0, 0x01); (0xBD, 0xC0); (0xA0, 0x44);
      (0xB0, 0x32) ]
  in
  (* hi-hat, snare and cymbal keyed together: their phases restart *)
  let noise_drums = drum_voices @ [ (0xBD, 0x20 lor 0x08 lor 0x02 lor 0x01) ] in
  List.iter
    (fun (name, writes, n) ->
      List.iter
        (fun k ->
          let early, write_early = synth [] in
          ignore (run early k);
          List.iter write_early writes;
          let late, write_late = synth ~tick:k [] in
          List.iter write_late writes;
          let a = run early n and b = run late n in
          let differ = ref 0 in
          Array.iteri (fun i v -> if v <> b.(i) then incr differ) a;
          check (Printf.sprintf "%s keyed at sample %d: started then or at 0 (%d of %d differ)" name k !differ n)
            (!differ = 0))
        [ 1; 4096; 100_003 ])
    [ ("vibrato, tremolo, slow attack", vib_trem_slow, 20000); ("noise drums", noise_drums, 8192) ]

(* ---------- ymfm ---------- *)

(* The DAC step a value of ymfm's lies on: 1 below 512, then doubling. *)
let dac_step v =
  let a = abs v in
  let rec go step lim = if a < lim then step else go (step * 2) (lim * 2) in
  go 1 512

let test_ymfm () =
  List.iter
    (fun (c : Ymfm_reference.case) ->
      let s, _ = synth c.writes in
      let mine = run s (c.skip + c.offset + Array.length c.samples) in
      let worst = ref 0 and bad = ref 0 in
      Array.iteri
        (fun i want ->
          let got = mine.(c.skip + c.offset + i) in
          let d = abs (got - want) in
          if d > dac_step want then incr bad;
          worst := max !worst d)
        c.samples;
      check (Printf.sprintf "ymfm %s: %d samples past one DAC step (worst %d)" c.name !bad !worst) (!bad = 0))
    Ymfm_reference.cases;
  (* within 3%: the share of full-volume samples moves with the noise *)
  List.iter
    (fun (l : Ymfm_reference.level) ->
      let s, _ = synth l.drum_writes in
      let mine = Array.sub (run s (l.from + l.count)) l.from l.count in
      let r = rms mine in
      check (Printf.sprintf "ymfm %s: rms %.0f, ymfm %.0f" l.drum r l.rms) (Float.abs (r -. l.rms) <= 0.03 *. l.rms))
    Ymfm_reference.levels

let () =
  test_tables ();
  test_frequency ();
  test_lfo ();
  test_envelope_times ();
  test_note_select ();
  test_repeat ();
  test_rhythm ();
  test_drums ();
  test_held_key ();
  test_start_time ();
  test_ymfm ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_endline "dos OPL2 synthesis: all passed"
