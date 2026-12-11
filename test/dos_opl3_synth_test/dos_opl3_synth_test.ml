(* RFC 0008 stage 2b: the OPL3's synthesizer on its own. ymfm's YMF262
   samples for the same writes (Ymfm_opl3_reference): outputs A and B,
   OPL3 mode off and on, waveforms 4-7, the second bank, the four
   4-operator connections with feedback, 104h written while notes play.
   Then what ymfm's scripts do not reach: the second channel of a pair
   keys only through the first and routes the pair (where this follows
   Nuked-OPL3, not ymfm), outputs C and D go nowhere, rhythm mode's drums
   follow their channels' output bits. *)

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

module S = Dos_opl_synth
module Ref = Ymfm_opl3_reference

let opl3 () =
  let regs = Dos_opl.create ~chip:Dos_opl.Opl3 () in
  let s = S.create regs ~tick:0 in
  (s, fun (r, v) -> Dos_opl.write regs r v; S.written s r)

(* Every sample the steps and then [n] more make, in order. *)
let play steps n =
  let s, write = opl3 () in
  let out = ref [] in
  let samples k =
    for _ = 1 to k do
      S.sample s;
      out := S.output s :: !out
    done
  in
  List.iter (function Ref.W w -> write w | Ref.G k -> samples k) steps;
  samples n;
  Array.of_list (List.rev !out)

let rms a =
  let sum = Array.fold_left (fun acc v -> acc +. (float_of_int v ** 2.)) 0. a in
  sqrt (sum /. float_of_int (Array.length a))

let exact_step = 2      (* Ref.Exact *)
let silent_step = 32    (* Ref.Silent_half *)
let fm_share = 0.02     (* Ref.Fm *)

(* ymfm's sample i against ours i + 1 (see Ymfm_opl3_reference), at
   twice ours *)
let test_ymfm () =
  List.iter
    (fun (c : Ref.case) ->
      let n = Array.length c.left in
      let mine = play c.steps (c.skip + n + 1) in
      (* both counts start at the first sample, the steps' own included *)
      let first = c.skip + 1 in
      let side pick want =
        let got = Array.init n (fun i -> 2 * pick mine.(first + i)) in
        let diff = Array.mapi (fun i g -> g - want.(i)) got in
        let worst = Array.fold_left (fun m d -> max m (abs d)) 0 diff in
        (* the samples ymfm puts near 0, and the worst of the others *)
        let loud = ref 0 in
        Array.iteri (fun i d -> if abs want.(i) > silent_step then loud := max !loud (abs d)) diff;
        (worst, !loud, rms diff, rms want)
      in
      List.iter
        (fun (label, pick, want) ->
          let worst, loud, d, level = side pick want in
          let ok, what =
            match c.kind with
            | Ref.Exact -> (worst <= exact_step, Printf.sprintf "worst %d, want <= %d" worst exact_step)
            | Ref.Silent_half ->
              ( worst <= silent_step && loud <= exact_step,
                Printf.sprintf "worst %d near 0 (want <= %d), %d elsewhere (want <= %d)" worst
                  silent_step loud exact_step )
            | Ref.Fm ->
              ( d <= fm_share *. level,
                Printf.sprintf "difference rms %.0f of %.0f, want <= %.0f%%" d level (fm_share *. 100.) )
          in
          check (Printf.sprintf "ymfm %s, %s: %s" c.name label what) ok)
        [ ("left", fst, c.left); ("right", snd, c.right) ])
    Ref.cases

let peak a pick = Array.fold_left (fun m v -> max m (abs (pick v))) 0 a

(* Channel 0's first operator at full volume with the given C0h bits;
   the caller keys it on. *)
let tone ~c0 = [ (0x20, 0x21); (0x40, 0x00); (0x60, 0xF0); (0x80, 0x0F); (0xC0, c0); (0xA0, 0x44) ]

let run writes n =
  let s, write = opl3 () in
  List.iter write writes;
  Array.init n (fun _ ->
      S.sample s;
      S.output s)

let test_routing () =
  (* outputs C and D only: neither side hears the channel *)
  let a = run ((0x105, 1) :: tone ~c0:0xC1 @ [ (0xB0, 0x32) ]) 2000 in
  check "C and D only: silent" (peak a fst = 0 && peak a snd = 0);
  (* the second channel of a pair keys with the first, not by itself *)
  let pair = [ (0x105, 1); (0x104, 1); (0x28, 0x21); (0x48, 0x00); (0x68, 0xF0); (0x88, 0x0F);
               (0x2B, 0x21); (0x4B, 0x00); (0x6B, 0xF0); (0x8B, 0x0F); (0xC0, 0x31); (0xC3, 0x31);
               (0xA0, 0x44); (0xA3, 0x44) ] in
  let a = run (pair @ [ (0xB3, 0x32) ]) 2000 in
  check "a pair's second channel does not key alone" (peak a fst = 0);
  let a = run (pair @ [ (0xB0, 0x32) ]) 2000 in
  check "the first channel keys the second's operators" (peak a fst > 1000);
  (* the pair comes out by the second channel's C0h bits (Nuked-OPL3
     OPL3_ChannelSetupAlg; ymfm would take the first's): A on channel 0,
     B on channel 3, heard on B only *)
  let routed =
    List.map (function 0xC0, _ -> (0xC0, 0x11) | 0xC3, _ -> (0xC3, 0x21) | w -> w) pair
  in
  let a = run (routed @ [ (0xB0, 0x32) ]) 2000 in
  check "a pair comes out by its second channel's bits" (peak a snd > 1000 && peak a fst = 0);
  (* rhythm mode: the bass drum takes channel 6's output bits *)
  let a =
    run
      [ (0x105, 1); (0x30, 0x01); (0x50, 0x00); (0x70, 0xF0); (0x90, 0x0F); (0x33, 0x01);
        (0x53, 0x00); (0x73, 0xF0); (0x93, 0x0F); (0xC6, 0x11); (0xA6, 0x44); (0xB6, 0x12);
        (0xBD, 0x30) ]
      2000
  in
  check "bass drum on channel 6's output A only" (peak a fst > 1000 && peak a snd = 0);
  (* snare (channel 7's second operator) on B, tom (channel 8's first)
     on A, each alone *)
  let drum op c0_reg bd =
    [ (0x105, 1); (0x20 + op, 0x01); (0x40 + op, 0x00); (0x60 + op, 0xF0); (0x80 + op, 0x0F);
      (0xC6, 0x00); (0xC7, 0x00); (0xC8, 0x00); (c0_reg, if c0_reg = 0xC7 then 0x20 else 0x10);
      (0xA7, 0x44); (0xB7, 0x12); (0xA8, 0x44); (0xB8, 0x12); (0xBD, bd) ]
  in
  let a = run (drum 0x14 0xC7 0x28) 2000 in
  check "snare on channel 7's output B only" (peak a snd > 1000 && peak a fst = 0);
  let a = run (drum 0x12 0xC8 0x24) 2000 in
  check "tom on channel 8's output A only" (peak a fst > 1000 && peak a snd = 0)

let () =
  test_ymfm ();
  test_routing ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_endline "dos OPL3 synthesis: all passed"
