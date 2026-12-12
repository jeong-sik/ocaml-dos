(* RFC 0008 stage 5a: the parallel-port DACs on their own. A Covox's DAC
   is the byte last written. A Disney Sound Source takes the latched byte
   when control bit 3 falls (pin 17 rises) into a 16-place FIFO, dropping
   it when full; the front leaves at each 7 kHz drain unless it is the last;
   status bit 6 says full. The drain grid; a FIFO drained by arithmetic is
   the FIFO drained one at a time; and the snapshot record. *)

module C = Dos_snap_codec
module L = Dos_lpt_dac

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

let check_int name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %d (%Xh) want %d (%Xh)\n%!" name got got want want
  end

let silence = 0x80
let full = 0x40

(* the Guide's control values: 04h powers the DSS up (pin 17 high), 0Ch
   pulls pin 17 low; the strobe is 0Ch, then 04h *)
let pin_high = 0x04
let pin_low = 0x0C
let places = 16
let out16 v = (v - silence) lsl 8

let bytes_of t =
  let w = C.writer () in
  L.write_state w t;
  C.contents w

let load s =
  let r = C.reader s in
  let t = L.read_state r in
  C.end_of_input r;
  t

let refused s = match load s with _ -> false | exception C.Invalid _ -> true

(* the latched byte clocked into the FIFO at [drain] *)
let push t ~drain v =
  L.write_data t v;
  L.write_control t ~drain pin_low;
  L.write_control t ~drain pin_high

let test_power_on () =
  List.iter
    (fun kind ->
      let t = L.create kind in
      let at = if kind = L.Covox then "Covox" else "Disney" in
      check_int (at ^ ": data reads 80h") (L.read_data t) silence;
      check_int (at ^ ": control reads 0Ch, pin 17 low") (L.read_control t) pin_low;
      check_int (at ^ ": status 0") (L.status t ~drain:0) 0;
      check_int (at ^ ": silent") (L.output t) 0;
      check (at ^ ": nothing waiting") (not (L.waiting t)))
    [ L.Covox; L.Disney ];
  check_int "data port" L.data_port 0x378;
  check_int "status port" L.status_port 0x379;
  check_int "control port" L.control_port 0x37A

let test_covox () =
  let t = L.create L.Covox in
  List.iter
    (fun v ->
      L.write_data t v;
      check_int (Printf.sprintf "%02Xh: the DAC at once" v) (L.output t) (out16 v);
      check_int (Printf.sprintf "%02Xh: read back" v) (L.read_data t) v)
    [ 0x00; 0x7F; 0x80; 0xFF ];
  L.write_data t 0x1FF;
  check_int "eight bits" (L.read_data t) 0xFF;
  L.write_control t ~drain:5 pin_high;
  L.write_control t ~drain:9 0x0C;
  check_int "control read back" (L.read_control t) 0x0C;
  L.write_control t ~drain:9 0x10C;
  check_int "control: eight bits" (L.read_control t) 0x0C;
  check_int "status 0" (L.status t ~drain:100) 0;
  check_int "no drains counted" (L.drained t) 0;
  check_int "the control port leaves the DAC" (L.output t) (out16 0xFF)

let test_disney_edge () =
  let t = L.create L.Disney in
  L.write_data t 0x10;
  check_int "the data port only latches" (L.output t) 0;
  L.write_control t ~drain:0 0x08;
  check "bit 2 falling clocks nothing" (not (L.waiting t));
  L.write_control t ~drain:0 pin_low;
  check "bit 3 held at 1 clocks nothing" (not (L.waiting t));
  L.write_control t ~drain:0 pin_high;
  check "bit 3 falling, pin 17 rising, clocks the byte in" (L.waiting t);
  check_int "behind the silent front" (L.output t) 0;
  L.write_data t 0x20;
  L.write_control t ~drain:0 0x00;
  L.pull t ~drain:1;
  check_int "one drain: the clocked byte" (L.output t) (out16 0x10);
  check "bit 3 held at 0 clocks nothing more" (not (L.waiting t));
  L.write_control t ~drain:1 pin_low;
  check "bit 3 rising, pin 17 falling, clocks nothing" (not (L.waiting t));
  L.write_control t ~drain:1 pin_high;
  L.pull t ~drain:2;
  check_int "the next strobe clocks the new byte" (L.output t) (out16 0x20);
  check_int "control read back" (L.read_control t) pin_high

let test_disney_fifo () =
  let t = L.create L.Disney in
  for i = 1 to places - 1 do
    check_int (Printf.sprintf "%d in the FIFO: not full" i) (L.status t ~drain:0) 0;
    push t ~drain:0 i
  done;
  check_int "sixteen with the front: full" (L.status t ~drain:0) full;
  push t ~drain:0 0xEE;
  check_int "a byte clocked into a full FIFO is dropped" (L.status t ~drain:0) full;
  check_int "one drain makes room" (L.status t ~drain:1) 0;
  check_int "the first byte is the front" (L.output t) (out16 1);
  L.pull t ~drain:(places - 1);
  check_int "fifteen drains: the last byte" (L.output t) (out16 (places - 1));
  check "nothing behind it" (not (L.waiting t));
  L.pull t ~drain:1_000_000;
  check_int "the last byte stays" (L.output t) (out16 (places - 1));
  check "a drain already counted is refused"
    (match L.pull t ~drain:999_999 with () -> false | exception Invalid_argument _ -> true)

(* drain k at second k / 7000 on a grid from cycle 0, at any speed *)
let test_grid () =
  List.iter
    (fun cpu_hz ->
      check_int (Printf.sprintf "%d Hz: 7000 drains a second" cpu_hz) (L.drains_by ~cpu_hz cpu_hz) 7000;
      let ok = ref true in
      for k = 0 to 20_000 do
        let c = L.drain_cycle ~cpu_hz k in
        if L.drains_by ~cpu_hz c <> k || (c > 0 && L.drains_by ~cpu_hz (c - 1) <> k - 1) then ok := false
      done;
      check (Printf.sprintf "%d Hz: drain_cycle is the first cycle of each drain" cpu_hz) !ok;
      (* 2^60 cycles: [c * 7000] would not fit in an int. The drains
         there, under 2^53, a float gives to within one. *)
      let far = L.drains_by ~cpu_hz (1 lsl 60) in
      let estimate = Float.to_int (ldexp 1. 60 *. 7000. /. float_of_int cpu_hz) in
      let c = L.drain_cycle ~cpu_hz far in
      check (Printf.sprintf "%d Hz: exact 2^60 cycles out" cpu_hz)
        (abs (far - estimate) <= 1 && c <= 1 lsl 60
         && L.drains_by ~cpu_hz c = far && L.drains_by ~cpu_hz (c - 1) = far - 1))
    [ 1_193_182; 4 * 1_193_182; 10 * 1_193_182; 1000 * 1_193_182 ]

(* random strobes, control bytes and pulls, with bursts that fill the
   FIFO: a FIFO pulled by arithmetic equals one stepped drain by drain *)
let test_pull_is_steps () =
  let st = Random.State.make [| 7000 |] in
  let a = L.create L.Disney and b = L.create L.Disney in
  let drain = ref 0 and fulls = ref 0 in
  for _ = 1 to 3000 do
    drain := !drain + (if Random.State.int st 4 = 0 then Random.State.int st 40 else 0);
    while L.drained b < !drain do
      L.step b
    done;
    let v = Random.State.int st 256 in
    let controls =
      match Random.State.int st 3 with
      | 0 -> [ Random.State.int st 256 ]
      | 1 -> [ pin_low; pin_high ]
      | _ -> List.concat (List.init (Random.State.int st 20) (fun _ -> [ pin_low; pin_high ]))
    in
    List.iter
      (fun t -> L.write_data t v; List.iter (L.write_control t ~drain:!drain) controls)
      [ a; b ];
    if L.status a ~drain:!drain = full then incr fulls;
    ignore (L.status b ~drain:!drain);
    if bytes_of a <> bytes_of b then check (Printf.sprintf "at drain %d: pulled as stepped" !drain) false
  done;
  check (Printf.sprintf "the FIFO was full at times (%d)" !fulls) (!fulls > 50);
  check "and drained" (L.drained a > 1000)

let test_copy () =
  let t = L.create L.Disney in
  push t ~drain:0 0x33;
  let c = L.copy t in
  let before = bytes_of c in
  push t ~drain:3 0x44;
  L.pull t ~drain:50;
  check "a copy keeps its FIFO" (bytes_of c = before);
  check_int "and its front" (L.output c) 0

let craft ?(kind = 1) ?(n = 0) ?(samples = []) ?(drains = 0) () =
  let w = C.writer () in
  C.put_u8 w ~what:"kind" C.byte kind;
  C.put_u8 w ~what:"data" C.byte 0x80;
  C.put_u8 w ~what:"control" C.byte pin_low;
  if kind = 1 then begin
    C.put_u8 w ~what:"front" C.byte 0x80;
    C.put_u8 w ~what:"n" C.byte n;
    List.iter (C.put_u8 w ~what:"s" C.byte) samples;
    C.put w ~what:"drains" C.any drains
  end;
  C.contents w

let test_state () =
  let covox = L.create L.Covox in
  L.write_data covox 0x12;
  L.write_control covox ~drain:0 0x0B;
  let c = load (bytes_of covox) in
  check "a Covox saved and read" (bytes_of c = bytes_of covox && L.kind c = L.Covox && L.output c = out16 0x12);
  let dss = L.create L.Disney in
  List.iter (fun v -> push dss ~drain:7 v) [ 1; 2; 3 ];
  L.write_data dss 0x99;
  let d = load (bytes_of dss) in
  check "a Disney saved and read" (bytes_of d = bytes_of dss && L.kind d = L.Disney);
  L.pull d ~drain:9;
  L.pull dss ~drain:9;
  check "and the same FIFO later" (bytes_of d = bytes_of dss && L.output d = out16 2);
  check "a crafted power-on Disney reads" (bytes_of (load (craft ())) = bytes_of (L.create L.Disney));
  check "kind 2 is refused" (refused (craft ~kind:2 ()));
  check "fifteen behind the front read"
    (not (refused (craft ~n:15 ~samples:(List.init 15 Fun.id) ())));
  check "sixteen behind the front are refused" (refused (craft ~n:16 ~samples:(List.init 16 Fun.id) ()));
  check "a negative drain count is refused" (refused (craft ~drains:(-1) ()))

let () =
  test_power_on ();
  test_covox ();
  test_disney_edge ();
  test_disney_fifo ();
  test_grid ();
  test_pull_is_steps ();
  test_copy ();
  test_state ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_string "dos lpt dac: all passed\n"
