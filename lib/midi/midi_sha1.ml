(* SHA-1 (FIPS 180-4, 6.1). See midi_sha1.mli. Words are 32 bits held in
   OCaml's 63-bit ints and masked after every sum and shift. *)

let mask = 0xFFFF_FFFF
let block = 64
let length_bytes = 8 (* the message length in bits, big-endian, ends the padding *)
let pad_byte = '\x80'
let rounds = 80

(* 4.2.1: one constant for each 20 rounds *)
let k_ch = 0x5A82_7999
let k_parity_1 = 0x6ED9_EBA1
let k_maj = 0x8F1B_BCDC
let k_parity_2 = 0xCA62_C1D6

(* 5.3.1: the initial hash value *)
let initial = [| 0x6745_2301; 0xEFCD_AB89; 0x98BA_DCFE; 0x1032_5476; 0xC3D2_E1F0 |]

let rotl n x = ((x lsl n) lor (x lsr (32 - n))) land mask

let word s at =
  (Char.code s.[at] lsl 24) lor (Char.code s.[at + 1] lsl 16) lor (Char.code s.[at + 2] lsl 8)
  lor Char.code s.[at + 3]

(* 6.1.2: one 64-byte block of [s] from [at] into the hash [h] *)
let compress h w s at =
  for t = 0 to 15 do
    w.(t) <- word s (at + (4 * t))
  done;
  for t = 16 to rounds - 1 do
    w.(t) <- rotl 1 (w.(t - 3) lxor w.(t - 8) lxor w.(t - 14) lxor w.(t - 16))
  done;
  let a = ref h.(0) and b = ref h.(1) and c = ref h.(2) and d = ref h.(3) and e = ref h.(4) in
  for t = 0 to rounds - 1 do
    let f, k =
      if t < 20 then ((!b land !c) lor (lnot !b land mask land !d), k_ch)
      else if t < 40 then (!b lxor !c lxor !d, k_parity_1)
      else if t < 60 then ((!b land !c) lor (!b land !d) lor (!c land !d), k_maj)
      else (!b lxor !c lxor !d, k_parity_2)
    in
    let temp = (rotl 5 !a + f + !e + k + w.(t)) land mask in
    e := !d;
    d := !c;
    c := rotl 30 !b;
    b := !a;
    a := temp
  done;
  h.(0) <- (h.(0) + !a) land mask;
  h.(1) <- (h.(1) + !b) land mask;
  h.(2) <- (h.(2) + !c) land mask;
  h.(3) <- (h.(3) + !d) land mask;
  h.(4) <- (h.(4) + !e) land mask

(* 5.1.1: the last bytes, 80h, zeros and the length in bits fill one or
   two final blocks *)
let tail s ~from =
  let rest = String.length s - from in
  let size = if rest + 1 + length_bytes <= block then block else 2 * block in
  let b = Bytes.make size '\000' in
  Bytes.blit_string s from b 0 rest;
  Bytes.set b rest pad_byte;
  let bits = String.length s * 8 in
  for i = 0 to length_bytes - 1 do
    Bytes.set b (size - 1 - i) (Char.chr ((bits lsr (8 * i)) land 0xFF))
  done;
  Bytes.unsafe_to_string b

let digest s =
  let h = Array.copy initial and w = Array.make rounds 0 in
  let whole = String.length s / block * block in
  let at = ref 0 in
  while !at < whole do
    compress h w s !at;
    at := !at + block
  done;
  let t = tail s ~from:whole in
  let at = ref 0 in
  while !at < String.length t do
    compress h w t !at;
    at := !at + block
  done;
  String.concat "" (Array.to_list (Array.map (Printf.sprintf "%08x") h))
