(* The second 8237A: channels 4-7 on the even ports C0h-DEh, the page
   registers 8Fh, 8Bh, 89h, 8Ah, and a device pulling 16-bit words.

   Contract: register n is at C0h + 2n; the odd ports are not the
   controller's. Address and count count words. A word's byte address is
   the address shifted left by one with the page's bits 1-7 above it, so
   the address wraps inside a 128KB page and page bit 0 is not used. A
   word is little-endian. TC, auto-init, decrement, the masks, the
   flip-flop and master clear work as on the first controller. *)

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

let check_int name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got %X want %X\n%!" name got want
  end

(* Register n of the second controller. *)
let port n = 0xC0 + (2 * n)
let address ch = port (2 * ch)
let count ch = port ((2 * ch) + 1)
let status = port 0x08
let single_mask = port 0x0A
let mode = port 0x0B
let clear_flip_flop = port 0x0C
let master_clear = port 0x0D
let clear_masks = port 0x0E
let all_masks = port 0x0F

(* DMA 4, 5, 6, 7: the second controller's channels 0-3. *)
let pages = [| 0x8F; 0x8B; 0x89; 0x8A |]
let channels = [| Dos_dma.Channel0; Dos_dma.Channel1; Dos_dma.Channel2; Dos_dma.Channel3 |]

(* Mode bytes, single mode: memory to device, then with auto-init, then
   with the address going down. The channel is in bits 1-0. *)
let read_once = 0x48
let read_auto = 0x58
let read_down = 0x68

let mem_size = 0x100000
let second () = Dos_dma.create_second ()

let out d p v = check (Printf.sprintf "port %Xh answers a write" p) (Dos_dma.port_out d p v)

let inp d p =
  match Dos_dma.port_in d p with
  | Some v -> v
  | None -> check (Printf.sprintf "port %Xh answers a read" p) false; 0

let read16 d p =
  let lo = inp d p in
  let hi = inp d p in
  (hi lsl 8) lor lo

let write16 d p v = out d p (v land 0xFF); out d p (v lsr 8)

let set_word mem at v =
  Bytes.set_uint8 mem at (v land 0xFF);
  Bytes.set_uint8 mem (at + 1) (v lsr 8)

let setup d ~ch ~page ~addr ~words ~mode:md =
  out d clear_flip_flop 0;
  out d mode (md lor ch);
  write16 d (address ch) addr;
  write16 d (count ch) (words - 1);
  out d pages.(ch) page;
  out d single_mask ch

let expect name got want ~terminal =
  match got with
  | Dos_dma.Data w ->
    check_int (name ^ " value") w.value want;
    check (name ^ " terminal") (w.terminal = terminal)
  | Dos_dma.Masked -> check (name ^ ": masked") false
  | Dos_dma.No_data _ -> check (name ^ ": no data") false

let test_ports () =
  let d = second () and first = Dos_dma.create () in
  check "power-on masked" (Dos_dma.pull d ~mem:(Bytes.make mem_size '\000') Dos_dma.Channel1 = Dos_dma.Masked);
  out d clear_flip_flop 0;
  write16 d (address 1) 0x1234;
  check_int "C4h reads back low then high" (read16 d (address 1)) 0x1234;
  write16 d (count 3) 0xBEEF;
  check_int "CEh is channel 7's count" (read16 d (count 3)) 0xBEEF;
  check "an odd port is not the controller's" (not (Dos_dma.port_out d 0xC5 0));
  check "nor is a read" (Dos_dma.port_in d 0xC5 = None);
  check "E0h is past it" (Dos_dma.port_in d 0xE0 = None);
  check "00h is the first controller's" (Dos_dma.port_in d 0x00 = None);
  check "83h is the first controller's" (not (Dos_dma.port_out d 0x83 1));
  check "the first does not answer C4h" (Dos_dma.port_in first 0xC4 = None);
  check "nor 8Bh" (not (Dos_dma.port_out first 0x8B 1));
  check_int "the mode register reads FFh" (inp d mode) 0xFF;
  check_int "DEh reads FFh" (inp d all_masks) 0xFF;
  check_int "the temporary register reads 0" (inp d master_clear) 0

(* Each page register reaches its own channel: a word at a different
   page for each. *)
let test_pages () =
  let d = second () and mem = Bytes.make mem_size '\000' in
  Array.iteri
    (fun ch page ->
      set_word mem (page lsl 16) (0x1100 * (ch + 1));
      setup d ~ch ~page ~addr:0 ~words:1 ~mode:read_once)
    [| 0x02; 0x04; 0x06; 0x08 |];
  Array.iteri
    (fun ch c ->
      check_int (Printf.sprintf "page register %Xh" pages.(ch)) (inp d pages.(ch)) (2 * (ch + 1));
      expect (Printf.sprintf "DMA %d" (ch + 4)) (Dos_dma.pull d ~mem c) (0x1100 * (ch + 1)) ~terminal:true)
    channels;
  check_int "TC on all four" (inp d status) 0x0F;
  check_int "reading the status cleared it" (inp d status) 0

(* Page 5: bit 0 is not used, so the page starts at 40000h. Address FFFFh
   is the word at 5FFFEh; the next wraps to 40000h. Page bit 0 used as an
   address bit would start the page at 50000h; a carry out of the 16-bit
   address would reach 60000h. Page bit 1 is clear, so the carry shows. *)
let test_words () =
  let d = second () and mem = Bytes.make mem_size '\000' in
  set_word mem 0x5FFFE 0x1234;
  set_word mem 0x40000 0x5678;
  set_word mem 0x50000 0xDEAD;
  set_word mem 0x60000 0xBEEF;
  setup d ~ch:1 ~page:0x05 ~addr:0xFFFF ~words:2 ~mode:read_once;
  check_int "the page register keeps bit 0" (inp d 0x8B) 0x05;
  expect "a word, low byte first" (Dos_dma.pull d ~mem Dos_dma.Channel1) 0x1234 ~terminal:false;
  check_int "the count counts words" (read16 d (count 1)) 0;
  check_int "the address counts words" (read16 d (address 1)) 0x0000;
  check_int "no TC yet" (inp d status) 0;
  expect "the address wraps in its 128KB page" (Dos_dma.pull d ~mem Dos_dma.Channel1) 0x5678 ~terminal:true;
  check_int "status shows TC on DMA 5" (inp d status) 0x02;
  check_int "count wraps to FFFFh" (read16 d (count 1)) 0xFFFF;
  check_int "address past the block" (read16 d (address 1)) 0x0001;
  check "the channel masks itself at TC" (Dos_dma.pull d ~mem Dos_dma.Channel1 = Dos_dma.Masked)

let test_auto_and_down () =
  let d = second () and mem = Bytes.make mem_size '\000' in
  set_word mem 0x200 0xA1A2;
  set_word mem 0x202 0xB1B2;
  setup d ~ch:1 ~page:0 ~addr:0x100 ~words:2 ~mode:read_auto;
  expect "auto first" (Dos_dma.pull d ~mem Dos_dma.Channel1) 0xA1A2 ~terminal:false;
  expect "auto TC" (Dos_dma.pull d ~mem Dos_dma.Channel1) 0xB1B2 ~terminal:true;
  check_int "count reloaded" (read16 d (count 1)) 1;
  check_int "address reloaded" (read16 d (address 1)) 0x100;
  expect "auto starts over" (Dos_dma.pull d ~mem Dos_dma.Channel1) 0xA1A2 ~terminal:false;
  setup d ~ch:2 ~page:0 ~addr:0x101 ~words:2 ~mode:read_down;
  expect "down reads the start" (Dos_dma.pull d ~mem Dos_dma.Channel2) 0xB1B2 ~terminal:false;
  expect "then the word below" (Dos_dma.pull d ~mem Dos_dma.Channel2) 0xA1A2 ~terminal:true

let test_masks () =
  let d = second () and mem = Bytes.make mem_size '\000' in
  setup d ~ch:1 ~page:0 ~addr:0x300 ~words:1 ~mode:read_auto;
  out d single_mask 0x05;
  check "single mask sets" (Dos_dma.pull d ~mem Dos_dma.Channel1 = Dos_dma.Masked);
  out d clear_masks 0;
  check "DCh clears every mask" (Dos_dma.pull d ~mem Dos_dma.Channel1 <> Dos_dma.Masked);
  out d all_masks 0x02;
  check "DEh bit 1 masks DMA 5" (Dos_dma.pull d ~mem Dos_dma.Channel1 = Dos_dma.Masked);
  out d all_masks 0x0D;
  check "DEh bit 1 clear unmasks it" (Dos_dma.pull d ~mem Dos_dma.Channel1 <> Dos_dma.Masked);
  out d (address 1) 0x00;  (* the low byte: leaves the flip-flop high *)
  out d master_clear 0;
  check_int "master clear drops TC" (inp d status) 0;
  check "master clear masks" (Dos_dma.pull d ~mem Dos_dma.Channel1 = Dos_dma.Masked);
  check_int "master clear resets the flip-flop" (read16 d (address 1)) 0x300

(* A word that starts on the last byte of an odd-sized memory takes its
   high byte from the start. *)
let test_odd_memory () =
  let d = second () and mem = Bytes.make 0x20001 '\000' in
  Bytes.set_uint8 mem 0x20000 0x34;
  Bytes.set_uint8 mem 0 0x12;
  setup d ~ch:1 ~page:0x02 ~addr:0 ~words:1 ~mode:read_once;
  expect "the high byte wraps with the memory" (Dos_dma.pull d ~mem Dos_dma.Channel1) 0x1234 ~terminal:true

let save d =
  let w = Dos_snap_codec.writer () in
  Dos_dma.write_state w d;
  Dos_snap_codec.contents w

let test_snapshot () =
  let d = second () and mem = Bytes.make mem_size '\000' in
  for i = 0 to 7 do set_word mem (0x60000 + (2 * i)) (0x100 + i) done;
  setup d ~ch:3 ~page:0x07 ~addr:0x8000 ~words:3 ~mode:read_auto;
  ignore (Dos_dma.pull d ~mem Dos_dma.Channel3);
  ignore (Dos_dma.pull d ~mem Dos_dma.Channel3);
  out d (address 0) 0x00;  (* flip-flop high in the snapshot *)
  let saved = save d in
  let r = second () in
  let reader = Dos_snap_codec.reader saved in
  Dos_dma.read_state reader r;
  Dos_snap_codec.end_of_input reader;
  check "the restored controller saves the same bytes" (String.equal (save r) saved);
  let pulls t = List.init 5 (fun _ -> Dos_dma.pull t ~mem Dos_dma.Channel3) in
  check "the restored controller moves the same words" (pulls d = pulls r);
  out r (address 0) 0x12;
  out r clear_flip_flop 0;
  check_int "the restored flip-flop took the high byte" (read16 r (address 0)) 0x1200

let () =
  test_ports ();
  test_pages ();
  test_words ();
  test_auto_and_down ();
  test_masks ();
  test_odd_memory ();
  test_snapshot ();
  if !failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !failed;
    exit 1
  end
  else print_string "dos dma second controller: all passed\n"
