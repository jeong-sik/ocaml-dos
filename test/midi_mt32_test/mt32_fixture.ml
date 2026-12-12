(* What the stage 4 tests share: the checks and the 7-bit addresses. *)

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

let checks name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %S want %S\n%!" name got want
  end

let checkl name got want =
  if got <> want then begin
    incr failed;
    let show l = String.concat " " (List.map string_of_int l) in
    Printf.eprintf "FAIL %s: got [%s] want [%s]\n%!" name (show got) (show want)
  end

(* An MT-32 address is three 7-bit bytes, 0xAABBCC. [address base n] is
   the address [n] bytes after [base]. *)
let to_offset a = ((a lsr 16) * 128 * 128) + (((a lsr 8) land 0x7F) * 128) + (a land 0x7F)
let of_offset n = ((n / (128 * 128)) lsl 16) lor (((n / 128) mod 128) lsl 8) lor (n mod 128)
let address base n = of_offset (to_offset base + n)

(* [got] within [tolerance] x [want] of [want] *)
let near_rel name got want tolerance =
  if Float.abs (got -. want) > tolerance *. Float.abs want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %g want %g (+-%g%%)\n%!" name got want (tolerance *. 100.)
  end

(* calls of [next] until [f] holds of its result, -1 past [limit] *)
let calls_until ?(limit = 1_000_000) next f =
  let rec go k = if k > limit then -1 else if f (next ()) then k else go (k + 1) in
  go 1
