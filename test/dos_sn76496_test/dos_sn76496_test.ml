(* RFC 0008 stage 4a: the SN76496 on its own. Silent at power-on; each
   attenuation step 2dB; a tone of period p flips every p ticks, 0 counting
   as 400h, and a new period does not restart the counter; the noise
   shifts every 32, 64, 128 ticks or twice tone 2's period, periodic noise
   a pulse every 15 shifts and white noise a 32767-shift sequence, reset by
   a control write; the tick grid; a chip counted by arithmetic is the
   chip counted one tick at a time; and the snapshot record. *)

module P = Dos_sn76496
module C = Dos_snap_codec

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

let check_int name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %d want %d\n%!" name got want
  end

(* Bytes a program sends: select a register with its low four bits, then
   a tone period's high six bits. *)
let period_bytes voice p = [ 0x80 lor (voice lsl 5) lor (p land 0xF); (p lsr 4) land 0x3F ]
let attenuation_byte voice n = 0x90 lor (voice lsl 5) lor n
let noise_byte control = 0xE0 lor control

let send chip bytes = List.iter (P.write chip ~tick:(P.tick chip)) bytes

(* A chip with only [voice] sounding, at no attenuation. *)
let only voice =
  let chip = P.create () in
  send chip [ attenuation_byte voice 0 ];
  chip

(* The ticks at which the level changes, over [n] ticks stepped one by
   one. *)
let changes chip n =
  let rec go k last acc =
    if k = n then List.rev acc
    else begin
      P.step chip;
      let l = P.level chip in
      go (k + 1) l (if l <> last then (P.tick chip, l) :: acc else acc)
    end
  in
  go 0 (P.level chip) []

let rec gaps = function a :: (b :: _ as rest) -> (b - a) :: gaps rest | [ _ ] | [] -> []

let db_level n = Float.to_int (Float.round (float_of_int P.channel_full *. (10. ** (-.float_of_int n /. 10.))))

let test_power_on () =
  let chip = P.create () in
  check_int "silent at power-on" (P.level chip) 0;
  check "and through a thousand ticks" (List.for_all (fun _ -> P.step chip; P.level chip = 0) (List.init 1000 Fun.id));
  P.pull chip ~tick:1_000_000;
  check_int "pulled a million ticks: still silent" (P.level chip) 0;
  check "a tick already counted is refused"
    (match P.pull chip ~tick:999_999 with () -> false | exception Invalid_argument _ -> true);
  check "every attenuation at 15: silent" (P.silent chip);
  send chip [ attenuation_byte 2 15 ];
  check "15 written again: silent" (P.silent chip);
  List.iter
    (fun voice ->
      let c = P.create () in
      send c [ attenuation_byte voice 14 ];
      check (Printf.sprintf "voice %d at 14: not silent" voice) (not (P.silent c)))
    [ 0; 1; 2; 3 ]

let test_levels () =
  check_int "full is 7FFFh over four voices" P.channel_full 8191;
  check_int "one step is -2dB" (db_level 1) 6506;
  for n = 0 to 15 do
    let chip = P.create () in
    send chip (period_bytes 1 1 @ [ attenuation_byte 1 n ]);
    P.step chip;
    check_int (Printf.sprintf "attenuation %d" n) (P.level chip) (if n = 15 then 0 else db_level n)
  done;
  let chip = P.create () in
  send chip (List.concat_map (fun v -> period_bytes v 1 @ [ attenuation_byte v 0 ]) [ 0; 1; 2 ]);
  P.step chip;
  check_int "three tones add" (P.level chip) (3 * P.channel_full)

let test_tone_periods () =
  List.iter
    (fun (p, every) ->
      let chip = only 2 in
      send chip (period_bytes 2 p);
      let flips = List.map fst (changes chip (6 * every)) in
      check_int (Printf.sprintf "period %Xh: the first flip at the first tick" p) (List.hd flips) 1;
      check (Printf.sprintf "period %Xh: a flip every %d ticks" p every)
        (List.length flips = 6 && List.for_all (( = ) every) (gaps flips)))
    [ (1, 1); (2, 2); (5, 5); (0x155, 0x155); (0x3FF, 0x3FF); (0, 0x400) ];
  (* a byte with bit 7 clear writes the selected tone's high bits only *)
  let chip = only 0 in
  send chip [ 0x83; 0x01; 0x02 ];
  ignore (changes chip 1);
  check "83h 01h 02h: period 23h" (List.for_all (( = ) 0x23) (gaps (List.map fst (changes chip (4 * 0x23)))));
  (* a selecting byte writes the low four bits only *)
  let chip = only 0 in
  send chip (period_bytes 0 0x123 @ [ 0x85 ]);
  ignore (changes chip 1);
  check "then 85h: period 125h" (List.for_all (( = ) 0x125) (gaps (List.map fst (changes chip (4 * 0x125)))));
  (* a new period does not restart the counter *)
  let chip = only 0 in
  send chip (period_bytes 0 100);
  ignore (changes chip 1);
  P.pull chip ~tick:(P.tick chip + 30);
  send chip (period_bytes 0 10);
  let flips = List.map fst (changes chip 200) in
  check_int "the old count runs out first" (List.hd flips) (1 + 100);
  check "then every 10" (List.for_all (( = ) 10) (gaps flips))

let test_selected () =
  let chip = only 0 in
  send chip (period_bytes 0 1 @ [ 0x9F; 0x03 ]);
  P.step chip;
  check_int "a byte with bit 7 clear writes the selected attenuation" (P.level chip) (db_level 3);
  send chip [ 0x9F ];
  check_int "and 9Fh turns it off" (P.level chip) 0

(* The noise at no attenuation, every other voice off, [control] written. *)
let noise control =
  let chip = only 3 in
  send chip [ noise_byte control ];
  chip

let rises l = List.filter_map (fun (k, v) -> if v > 0 then Some k else None) l

let test_periodic_noise () =
  List.iter
    (fun (control, shift) ->
      let chip = noise control in
      let l = changes chip (40 * shift) in
      check (Printf.sprintf "control %d: on for one shift" control)
        (List.for_all (fun (k, v) -> v = 0 || List.mem_assoc (k + shift) l) l);
      let r = rises l in
      check (Printf.sprintf "control %d: a pulse every 15 shifts of %d ticks" control shift)
        (List.length r >= 2 && List.for_all (( = ) (15 * shift)) (gaps r));
      (* a fresh chip's counter is 0, so it shifts at tick 1 first *)
      check (Printf.sprintf "control %d: pulses on the shift grid" control)
        (List.for_all (fun k -> (k - 1) mod shift = 0) r))
    [ (0, 32); (1, 64); (2, 128) ];
  let chip = only 3 in
  send chip (period_bytes 2 7 @ [ noise_byte 3 ]);
  let r = rises (changes chip (40 * 14)) in
  check "control 3: shifts every twice tone 2's period" (List.length r >= 2 && List.for_all (( = ) (15 * 14)) (gaps r))

(* The noise output at each of [n] shifts of [shift] ticks. *)
let noise_bits chip ~shift n =
  Array.init n (fun _ ->
      P.pull chip ~tick:(P.tick chip + shift);
      P.level chip > 0)

let test_white_noise () =
  let period = 32767 in
  let bits = noise_bits (noise 4) ~shift:32 (2 + (2 * period)) in
  let repeats_after p = Array.for_all Fun.id (Array.init period (fun k -> bits.(2 + k) = bits.(2 + k + p))) in
  check "white noise repeats after 32767 shifts" (repeats_after period);
  List.iter
    (fun d -> check (Printf.sprintf "and not after %d" (period / d)) (not (repeats_after (period / d))))
    [ 7; 31; 151 ];
  let ones = Array.fold_left (fun n b -> if b then n + 1 else n) 0 (Array.sub bits 2 period) in
  check_int "half the shifts give 1, less one" ones 16384;
  let chip = noise 4 in
  ignore (noise_bits chip ~shift:32 1000);
  send chip [ noise_byte 4 ];
  check "a control write starts it again" (noise_bits chip ~shift:32 200 = Array.sub bits 0 200);
  let chip = noise 4 in
  ignore (noise_bits chip ~shift:32 50);
  send chip [ 0x9F; noise_byte 0 ];
  send chip [ noise_byte 4 ];
  check "so does one between other writes" (noise_bits chip ~shift:32 200 = Array.sub bits 0 200);
  let chip = only 3 in
  send chip [ noise_byte 0; 0x04 ];
  check "a byte with bit 7 clear writes the noise control" (noise_bits chip ~shift:32 200 = Array.sub bits 0 200)

let test_tick_grid () =
  let second = Dos_ports.speed_hz Dos_ports.pc_speed in
  (* the PC's 4.77MHz is 4 cycles a PIT tick *)
  check_int "a second at 4.77MHz: 3579545 / 16 ticks" (P.ticks_by ~speed:4 second) 223721;
  List.iter
    (fun speed ->
      List.iter
        (fun k ->
          let c = P.tick_cycle ~speed k in
          check (Printf.sprintf "speed %d, tick %d: counted at its cycle" speed k) (P.ticks_by ~speed c = k);
          check (Printf.sprintf "speed %d, tick %d: not before" speed k) (P.ticks_by ~speed (c - 1) = k - 1))
        [ 1; 2; 3; 4; 5; 1000; 1_000_001 ])
    [ 1; 2; 4; 7; 33 ];
  check_int "three ticks take sixteen PIT ticks" (P.tick_cycle ~speed:5 3) (16 * 5)

let bytes_of chip =
  let w = C.writer () in
  P.write_state w chip;
  C.contents w

(* A chip written at random ticks, once counted by [pull] and once tick by
   tick, is the same chip at every write and every tick. *)
let test_pull_is_steps () =
  Random.init 76496;
  let a = P.create () and b = P.create () in
  let agree = ref true and levels = ref true in
  for _ = 1 to 2000 do
    let gap = match Random.int 10 with 0 -> Random.int 300_000 | 1 -> 0 | _ -> Random.int 3000 in
    let v = Random.int 256 in
    P.pull a ~tick:(P.tick a + gap);
    for _ = 1 to gap do
      P.step b
    done;
    P.write a ~tick:(P.tick a) v;
    P.write b ~tick:(P.tick b) v;
    if bytes_of a <> bytes_of b then agree := false
  done;
  check "pulled and stepped: the same chip after every write" !agree;
  (* the same, level by level, over a fast noise *)
  let a = P.create () and b = P.create () in
  send a (period_bytes 2 1 @ [ noise_byte 7; 0xF0; 0xD0 ]);
  send b (period_bytes 2 1 @ [ noise_byte 7; 0xF0; 0xD0 ]);
  for k = 1 to 20_000 do
    P.step b;
    if k mod 7 = 0 then begin
      P.pull a ~tick:k;
      if P.level a <> P.level b then levels := false
    end
  done;
  check "and the same level at the ticks pulled to" !levels;
  (* a long silence: the noise shifts millions of times *)
  List.iter
    (fun control ->
      let a = P.create () and b = P.create () in
      send a (period_bytes 2 1 @ [ noise_byte control ]);
      send b (period_bytes 2 1 @ [ noise_byte control ]);
      let n = 10_000_019 in
      P.pull a ~tick:n;
      for _ = 1 to n do
        P.step b
      done;
      check (Printf.sprintf "control %d: ten million ticks pulled at once" control) (bytes_of a = bytes_of b))
    [ 3; 7 ]

let test_copy () =
  let chip = only 0 in
  send chip (period_bytes 0 3);
  let before = bytes_of chip in
  let c = P.copy chip in
  for _ = 1 to 7 do
    P.step c
  done;
  send c [ 0x80; noise_byte 4; 0x9F ];
  check_int "a copy moves on its own" (P.tick chip) 0;
  check "the chip keeps its bytes" (bytes_of chip = before)

(* A record written field by field: power-on unless a field is given. *)
let crafted ?(att = 15) ?(noise = 0) ?(selected = 0) ?(count = 0) ?(noise_count = 0) ?(lfsr = 0x10000) () =
  let w = C.writer () in
  for _ = 1 to 3 do
    C.put w ~what:"period" C.any 0
  done;
  C.put_u8 w ~what:"attenuation" C.byte att;
  for _ = 1 to 3 do
    C.put_u8 w ~what:"attenuation" C.byte 15
  done;
  C.put_u8 w ~what:"noise" C.byte noise;
  C.put_u8 w ~what:"selected" C.byte selected;
  C.put w ~what:"count" C.any count;
  for _ = 1 to 2 do
    C.put w ~what:"count" C.any 0
  done;
  C.put w ~what:"count" C.any noise_count;
  for _ = 1 to 3 do
    C.put_bool w false
  done;
  C.put w ~what:"lfsr" C.any lfsr;
  C.put w ~what:"tick" C.any 0;
  C.contents w

let load s =
  let chip = P.create () in
  let r = C.reader s in
  P.read_state r chip;
  C.end_of_input r;
  chip

let refused s = match load s with _ -> false | exception C.Invalid _ -> true

let test_state () =
  let chip = P.create () in
  send chip (period_bytes 1 0x2AB @ [ attenuation_byte 1 5; noise_byte 5; 0xF2 ]);
  P.pull chip ~tick:123_457;
  send chip [ 0xA0 ];
  let s = bytes_of chip in
  let c = load s in
  check "saved and read: the same bytes" (bytes_of c = s);
  P.pull chip ~tick:200_000;
  P.pull c ~tick:200_000;
  check "and the same chip later" (bytes_of c = bytes_of chip && P.level c = P.level chip);
  check "a crafted record of power-on reads" (bytes_of (load (crafted ())) = bytes_of (P.create ()));
  check "attenuation 16 is refused" (refused (crafted ~att:16 ()));
  check "register 8 is refused" (refused (crafted ~selected:8 ()));
  check "a tone count past 400h is refused" (refused (crafted ~count:0x401 ()));
  check "a noise register past 17 bits is refused" (refused (crafted ~lfsr:0x20000 ()));
  check "a noise count of 800h reads" (not (refused (crafted ~noise_count:0x800 ())));
  check "a noise count past 800h is refused" (refused (crafted ~noise_count:0x801 ()));
  (* control 3 with tone 2 at period 0: the noise counts from 800h *)
  let chip = P.create () in
  send chip (period_bytes 2 0 @ [ noise_byte 3 ]);
  P.pull chip ~tick:10;
  check "a chip counting the noise from 800h saves and reads" (bytes_of (load (bytes_of chip)) = bytes_of chip);
  (* records no chip reaches still pull as they step, in either mode *)
  List.iter
    (fun lfsr ->
      List.iter
        (fun noise ->
          let a = load (crafted ~noise ~lfsr ()) and b = load (crafted ~noise ~lfsr ()) in
          let n = 1_000_003 in
          P.pull a ~tick:n;
          for _ = 1 to n do
            P.step b
          done;
          check (Printf.sprintf "shift register %05Xh, control %d: pulled as stepped" lfsr noise)
            (bytes_of a = bytes_of b))
        [ 0; 4; 3; 7 ])
    [ 0; 1; 2; 3; 0x15555; 0x1FFFF ]

let () =
  test_power_on ();
  test_levels ();
  test_tone_periods ();
  test_selected ();
  test_periodic_noise ();
  test_white_noise ();
  test_tick_grid ();
  test_pull_is_steps ();
  test_copy ();
  test_state ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_string "dos sn76496: all passed\n"
