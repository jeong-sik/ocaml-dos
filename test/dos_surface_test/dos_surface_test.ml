(* DOS/BIOS 표면 회귀 — 실제 COM 프로그램을 기계에 태워 결과를 읽는다.
   게스트가 보는 것만 증거로 쓴다: 화면, 게스트 메모리, 마운트 표. *)

let mount m name data =
  match Dos_machine.mount_file m name data with
  | Ok () -> ()
  | Error e -> failwith ("mount " ^ e)

let failed = ref 0

let check name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s: got=%d (0x%x) want=%d (0x%x)\n%!" name got got want
      want
  end

let check_s name got want =
  if got <> want then begin
    incr failed;
    Printf.eprintf "FAIL %s:\n  got=%S\n  want=%S\n%!" name got want
  end

let check_true name cond =
  if not cond then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

(* ---------- 아주 작은 어셈블러 ---------- *)

let b n = String.make 1 (Char.chr (n land 0xff))
let w n = b n ^ b (n lsr 8)
let mov_ah n = "\xb4" ^ b n
let mov_al n = "\xb0" ^ b n
let mov_ax n = "\xb8" ^ w n
let mov_bx n = "\xbb" ^ w n
let mov_bl n = "\xb3" ^ b n
let mov_cx n = "\xb9" ^ w n
let mov_dx n = "\xba" ^ w n
let mov_bx_ax = "\x89\xc3"
let int_ n = "\xcd" ^ b n
let store_ax a = "\xa3" ^ w a
let store_cx a = "\x89\x0e" ^ w a
let store_dx a = "\x89\x16" ^ w a
let mov_ax_es = "\x8c\xc0"
let mov_ax_ds = "\x8c\xd8"
let store_bx a = "\x89\x1e" ^ w a
let sbb_ax_ax = "\x19\xc0"
let sbb_cx_cx = "\x19\xc9"
let quit = mov_ax 0x4c00 ^ int_ 0x21

(* COM 은 0x100 에 실린다. 데이터를 코드 뒤에 붙이고, 코드가 쓰는
   데이터 오프셋은 코드 길이에서 나온다 — 인코딩 길이가 고정이라
   더미 오프셋으로 한 번 재면 된다. *)
let assemble code_of data =
  let off = 0x100 + String.length (code_of 0) in
  code_of off ^ data

let psp_base = 0x1000 * 16
let scratch = 0x2000
let peek m off = Dos_machine.mem_read m (psp_base + off)
let peek16 m off = peek m off lor (peek m (off + 1) lsl 8)

let run_com ?(steps = 500_000) ?(mounts = []) code =
  let m = Dos_machine.create () in
  List.iter (fun (n, d) -> mount m n d) mounts;
  Dos_machine.load_com m code;
  Dos_machine.run m ~max_steps:steps;
  m

let screen_line m n =
  let s = Dos_machine.screen_text m in
  List.nth (String.split_on_char '\n' s) n

let trim_right s =
  let n = ref (String.length s) in
  while !n > 0 && s.[!n - 1] = ' ' do decr n done;
  String.sub s 0 !n

(* ---------- INT 21h ---------- *)

let test_print_string () =
  let m =
    run_com
      (assemble
         (fun off -> mov_ah 0x09 ^ mov_dx off ^ int_ 0x21 ^ quit)
         "HELLO$")
  in
  check_s "AH=09 문자열 출력" (trim_right (screen_line m 0)) "HELLO"

let test_version () =
  let m =
    run_com (assemble (fun _ -> mov_ah 0x30 ^ int_ 0x21 ^ store_ax scratch ^ quit) "")
  in
  (* AL=주 버전 5, AH=부 버전 0 *)
  check "AH=30 DOS 버전" (peek16 m scratch) 0x0005

let test_clock_is_deterministic () =
  let code =
    assemble (fun _ -> mov_ah 0x2C ^ int_ 0x21 ^ store_cx scratch
                       ^ store_dx (scratch + 2) ^ quit) ""
  in
  let m = Dos_machine.create () in
  Dos_machine.set_clock m ~year:1992 ~month:3 ~day:4 ~hour:13 ~minute:45
    ~second:7;
  Dos_machine.load_com m code;
  Dos_machine.run m ~max_steps:100_000;
  check "AH=2C 시" (peek m (scratch + 1)) 13;
  check "AH=2C 분" (peek m scratch) 45;
  check "AH=2C 초" (peek m (scratch + 3)) 7;
  (* 같은 프로그램을 다시 태우면 같은 값이 나와야 한다 *)
  let m2 = Dos_machine.create () in
  Dos_machine.set_clock m2 ~year:1992 ~month:3 ~day:4 ~hour:13 ~minute:45
    ~second:7;
  Dos_machine.load_com m2 code;
  Dos_machine.run m2 ~max_steps:100_000;
  check "AH=2C 재현" (peek16 m2 scratch) (peek16 m scratch)

let test_date () =
  let code =
    assemble (fun _ -> mov_ah 0x2A ^ int_ 0x21 ^ store_cx scratch
                       ^ store_dx (scratch + 2) ^ store_ax (scratch + 4) ^ quit) ""
  in
  let m = Dos_machine.create () in
  Dos_machine.set_clock m ~year:1992 ~month:3 ~day:4 ~hour:0 ~minute:0
    ~second:0;
  Dos_machine.load_com m code;
  Dos_machine.run m ~max_steps:100_000;
  check "AH=2A 연" (peek16 m scratch) 1992;
  check "AH=2A 월" (peek m (scratch + 3)) 3;
  check "AH=2A 일" (peek m (scratch + 2)) 4;
  (* 1992-03-04 는 수요일 *)
  check "AH=2A 요일" (peek m (scratch + 4)) 3

(* 실기 DOS 는 .EXE/.COM 에 남은 메모리를 통째로 준다. 먼저 제 블록을
   줄여야(AH=4Ah) 할당(AH=48h)이 성공한다 — Turbo Pascal 이 그렇게 한다. *)
let test_memory_allocation () =
  let m =
    run_com
      (assemble
         (fun _ ->
           mov_ah 0x48 ^ mov_bx 0x0100 ^ int_ 0x21 ^ sbb_ax_ax
           ^ store_ax scratch                      (* 실패면 FFFF *)
           ^ mov_ah 0x4A ^ mov_bx 0x0100 ^ int_ 0x21
           ^ mov_ah 0x48 ^ mov_bx 0x0020 ^ int_ 0x21
           ^ store_ax (scratch + 2) ^ sbb_cx_cx ^ store_cx (scratch + 4)
           ^ quit)
         "")
  in
  check "줄이기 전 할당은 실패" (peek16 m scratch) 0xFFFF;
  check "줄인 뒤 할당은 성공" (peek16 m (scratch + 4)) 0x0000;
  check_true "받은 세그먼트는 프로그램 뒤"
    (peek16 m (scratch + 2) >= 0x1100 && peek16 m (scratch + 2) < 0xA000)

let test_file_round_trip () =
  let name = "T.DAT\000" in
  let payload = "XYZ" in
  let m =
    run_com
      (assemble
         (fun off ->
           let name_off = off and data_off = off + String.length name in
           mov_ah 0x3C ^ mov_cx 0 ^ mov_dx name_off ^ int_ 0x21 ^ mov_bx_ax
           ^ mov_ah 0x40 ^ mov_cx 3 ^ mov_dx data_off ^ int_ 0x21
           ^ mov_ah 0x3E ^ int_ 0x21
           ^ mov_ah 0x3D ^ mov_al 0 ^ mov_dx name_off ^ int_ 0x21 ^ mov_bx_ax
           ^ mov_ah 0x3F ^ mov_cx 3 ^ mov_dx scratch ^ int_ 0x21
           ^ store_ax (scratch + 8)
           ^ mov_ah 0x3E ^ int_ 0x21 ^ quit)
         (name ^ payload))
  in
  check "읽은 바이트 수" (peek16 m (scratch + 8)) 3;
  let got = String.init 3 (fun i -> Char.chr (peek m (scratch + i))) in
  check_s "파일 왕복" got payload;
  check_s "호스트가 꺼낸 내용"
    (match Dos_machine.read_mounted m "T.DAT" with Some s -> s | None -> "")
    payload

let test_find_first_next () =
  let pattern = "*.TXT\000" in
  let m =
    run_com
      ~mounts:[ ("AB.TXT", "aa"); ("CD.TXT", "bbb"); ("EF.DAT", "c") ]
      (assemble
         (fun off ->
           mov_ah 0x1A ^ mov_dx scratch ^ int_ 0x21      (* DTA *)
           ^ mov_ah 0x4E ^ mov_cx 0 ^ mov_dx off ^ int_ 0x21
           ^ sbb_ax_ax ^ store_ax (scratch + 0x40)
           ^ mov_ah 0x4F ^ int_ 0x21 ^ sbb_cx_cx ^ store_cx (scratch + 0x42)
           ^ quit)
         pattern)
  in
  check "findfirst 성공" (peek16 m (scratch + 0x40)) 0x0000;
  check "findnext 성공" (peek16 m (scratch + 0x42)) 0x0000;
  (* 두 번째 이름이 DTA 에 남아 있다 — 정렬이라 CD.TXT *)
  let name =
    let b = Buffer.create 12 in
    let i = ref 0 in
    while peek m (scratch + 0x1E + !i) <> 0 && !i < 12 do
      Buffer.add_char b (Char.chr (peek m (scratch + 0x1E + !i)));
      incr i
    done;
    Buffer.contents b
  in
  check_s "findnext 이름" name "CD.TXT";
  check_true "와일드카드가 확장자를 가린다"
    (Dos_dos.matches_pattern ~pattern:"*.TXT" ~name:"AB.TXT"
     && not (Dos_dos.matches_pattern ~pattern:"*.TXT" ~name:"EF.DAT"))

(* AH=0Ch 은 키 버퍼를 비운 뒤 AL 이 가리키는 입력 기능을 실제로 부른다.
   비우기만 하고 끝내면 게스트는 오지 않을 글자를 기다린다. *)
let test_flush_then_input () =
  let m = Dos_machine.create () in
  Dos_machine.load_com m
    (assemble
       (fun _ -> mov_ax 0x0C08 ^ int_ 0x21 ^ store_ax scratch ^ quit) "");
  (* Keys already in the BIOS buffer when the flush runs: 'a' and 'b'. *)
  List.iter (Dos_state.ring_push m) [ 0x1E61; 0x3062 ];
  Dos_machine.run m ~max_steps:100_000;
  check_true "AH=0C 하위 읽기가 호출자를 막는다" (not (Dos_machine.exited m));
  check_true "버퍼가 비었다" (Dos_machine.kbd_waiting m);
  Dos_machine.type_string m "z";
  Dos_machine.run m ~max_steps:100;
  check "대기 재개는 새 키를 다시 비우지 않는다" (peek m scratch) (Char.code 'z');
  check_true "키를 받은 호출자가 종료한다" (Dos_machine.exited m)

(* dup 은 같은 열린 파일을 가리킨다 — 두 핸들이 위치를 나눠 쓴다. *)
let test_dup_shares_position () =
  let name = "D.DAT\000" in
  let m =
    run_com
      (assemble
         (fun off ->
           let name_off = off and a_off = off + String.length name in
           let b_off = a_off + 2 in
           mov_ah 0x3C ^ mov_cx 0 ^ mov_dx name_off ^ int_ 0x21 ^ mov_bx_ax
           ^ mov_ah 0x40 ^ mov_cx 2 ^ mov_dx a_off ^ int_ 0x21
           ^ mov_ah 0x45 ^ int_ 0x21 ^ mov_bx_ax      (* dup — BX=새 핸들 *)
           ^ mov_ah 0x40 ^ mov_cx 2 ^ mov_dx b_off ^ int_ 0x21
           ^ mov_ah 0x3E ^ int_ 0x21 ^ quit)
         (name ^ "AB" ^ "CD"))
  in
  check_s "dup 이 위치를 이어 쓴다"
    (match Dos_machine.read_mounted m "D.DAT" with Some s -> s | None -> "")
    "ABCD"

(* 이름으로 키를 부르는 표. 하네스가 16진수 워드를 손으로 쓰지 않아도
   되고, 자리 없는 글자는 조용히 통과하지 않고 거절당한다. *)
let test_key_names () =
  let ok name want =
    match Dos_machine.key_of_string name with
    | Ok w -> check ("key_of_string " ^ name) w want
    | Error e -> incr failed; Printf.eprintf "FAIL %s: %s\n%!" name e
  in
  ok "up" 0x4800;
  ok "RIGHT" 0x4D00;
  ok "enter" 0x1C0D;
  ok "return" 0x1C0D;
  ok "esc" 0x011B;
  ok "space" 0x3920;
  ok "f10" 0x4400;
  ok "a" 0x1E61;
  ok "1" 0x0231;
  (* 글에 든 줄바꿈은 Enter 다. 1C0Ah 는 Ctrl+Enter 다(#275). *)
  ok "\n" 0x1C0D;
  ok "\r" 0x1C0D;
  check_true "모르는 이름은 거절"
    (Result.is_error (Dos_machine.key_of_string "hyperspace"));
  (* US 자판에 자리가 없는 글자를 0 번 스캔 코드로 넣으면 게스트가 엉뚱한
     키로 읽는다 — 조용히 통과시키지 않는다. *)
  check_true "자리 없는 글자는 거절"
    (Result.is_error (Dos_machine.key_of_string "\xe9"));
  (* ~ 는 ` 키를 윗글쇠로 치는 글자다 *)
  ok "~" 0x297E;
  check_s "이름으로 되돌리기" (Dos_machine.key_to_string 0x4800) "up";
  check_s "글자로 되돌리기" (Dos_machine.key_to_string 0x1E61) "a"

(* 게스트가 INT 16h AH=00 으로 읽은 키의 워드 *)
let word_guest_reads push =
  let m = Dos_machine.create () in
  Dos_machine.load_com m
    (assemble
       (fun _ -> mov_ah 0 ^ int_ 0x16 ^ store_ax scratch ^ quit) "");
  push m;
  Dos_machine.run m ~max_steps:100_000;
  peek16 m scratch

(* 이름으로 부른 키가 게스트에게 실제로 닿는가 *)
let test_named_key_reaches_guest () =
  let named name m =
    match Dos_machine.key_of_string name with
    | Ok w -> Dos_machine.push_key m w
    | Error e -> failwith e
  in
  check "게스트가 읽은 워드" (word_guest_reads (named "up")) 0x4800;
  (* 한 글자씩 부르는 길과 [push_ascii] 는 같은 줄바꿈을 같은 키로 넣는다 *)
  check "key_of_string 의 줄바꿈은 게스트에게 Enter 다" (word_guest_reads (named "\n")) 0x1C0D;
  check "push_ascii 의 줄바꿈도 Enter 다"
    (word_guest_reads (fun m -> Dos_machine.push_ascii m '\n')) 0x1C0D

(* 화면 지문과 입력 요구 계수 — 하네스가 "게스트가 반응을 끝냈나" 를
   판정하는 두 신호다. 굶주림 래치는 "지금 기다리는가" 만 답하므로,
   한 구간 안에서 물었다가 받아간 것을 보려면 계수가 필요하다. *)
let test_screen_digest_follows_the_screen () =
  let m = Dos_machine.create () in
  Dos_machine.load_com m
    (assemble
       (fun off -> mov_ah 0x09 ^ mov_dx off ^ int_ 0x21 ^ "\xeb\xfe") "Z$");
  let blank = Dos_machine.screen_digest m in
  Dos_machine.run m ~max_steps:100_000;
  let written = Dos_machine.screen_digest m in
  check_true "글자가 찍히면 지문이 바뀐다" (written <> blank);
  (* 프로그램은 이제 제자리를 돌 뿐이다 — 화면이 안 변하니 지문도 같다 *)
  ignore (Dos_machine.run_until m ~max_steps:200_000 ~stop:(fun _ -> false));
  check "화면이 안 변하면 지문도 같다" (Dos_machine.screen_digest m) written

let test_input_requests_count_empty_reads () =
  let poll_twice =
    assemble (fun _ -> mov_ah 0x01 ^ int_ 0x16 ^ mov_ah 0x01 ^ int_ 0x16 ^ quit) ""
  in
  let m = Dos_machine.create () in
  Dos_machine.load_com m poll_twice;
  check "시작은 0" (Dos_machine.input_requests m) 0;
  Dos_machine.run m ~max_steps:100_000;
  check "빈 링을 두 번 물었다" (Dos_machine.input_requests m) 2;
  (* 링에 키가 있으면 굶지 않는다. AH=01 은 들여다볼 뿐 꺼내지 않으므로
     두 번째 폴링도 같은 키를 본다 — 그래서 둘 다 안 센다. *)
  let m2 = Dos_machine.create () in
  Dos_machine.load_com m2 poll_twice;
  Dos_machine.type_string m2 "a";
  Dos_machine.run m2 ~max_steps:100_000;
  check "키가 있으면 안 센다" (Dos_machine.input_requests m2) 0

(* 키보드를 직접 읽는 게임은 INT 16h 를 부르지 않고 BDA 링의 머리
   (0040:001A)를 꼬리(0040:001C)와 견준다 — 삼국지3 의 카피프로텍션과
   이름 입력이 그렇다(로고 뒤로 INT 16h 가 한 번도 안 불린다). 머리를
   읽는 것도 키를 묻는 것이므로, 빈 링이면 INT 16h 와 똑같이 센다. *)
let test_direct_ring_poll_counts_as_request () =
  let read_head_twice =
    (* mov ax,0040h; mov ds,ax; (mov ax,[001Ah]; cmp ax,[001Ch]) x2 *)
    let peek = "\xa1\x1a\x00\x3b\x06\x1c\x00" in
    assemble (fun _ -> "\xb8\x40\x00\x8e\xd8" ^ peek ^ peek ^ quit) ""
  in
  let m = Dos_machine.create () in
  Dos_machine.load_com m read_head_twice;
  Dos_machine.run m ~max_steps:100_000;
  check "빈 링의 머리를 두 번 읽었다" (Dos_machine.input_requests m) 2;
  check_true "직접 폴링도 기다림으로 보인다" (Dos_machine.kbd_waiting m);
  let m2 = Dos_machine.create () in
  Dos_machine.load_com m2 read_head_twice;
  Dos_machine.type_string m2 "a";
  Dos_machine.run m2 ~max_steps:100_000;
  check "키가 있으면 안 센다" (Dos_machine.input_requests m2) 0;
  check_true "키가 있으면 기다리지 않는다" (not (Dos_machine.kbd_waiting m2))

(* AH=01h 의 답은 ZF 로 돌아간다 — 스텁의 iret 이 프레임의 플래그를
   되돌리므로 프레임 워드를 고쳐야 호출자의 je/jne 가 본다. 삼국지3
   메뉴 대기 루프가 je 를 항상 탄 채 키를 못 받은 실측을 고정한다. *)
let test_int16_ah01_reports_key_via_zf () =
  let probe =
    assemble
      (fun _ ->
         mov_ah 0x01 ^ int_ 0x16
         ^ "\x75\x05"  (* jne have — 키가 있으면 ZF=0 *)
         ^ "\xb8\x00\x00"  (* mov ax,0 — 없음 경로 *)
         ^ "\xeb\x03"  (* jmp done *)
         ^ "\xb8\x01\x00"  (* have: mov ax,1 *)
         ^ store_ax scratch ^ quit)
      ""
  in
  let m = Dos_machine.create () in
  Dos_machine.load_com m probe;
  Dos_machine.run m ~max_steps:100_000;
  check "빈 링이면 je 를 탄다(0)" (peek16 m scratch) 0;
  let m2 = Dos_machine.create () in
  Dos_machine.load_com m2 probe;
  Dos_machine.type_string m2 "a";
  Dos_machine.run m2 ~max_steps:100_000;
  check "키가 있으면 jne 를 탄다(1)" (peek16 m2 scratch) 1

(* 같은 이치로 INT 21h 의 성공/실패는 CF 로 돌아간다. 파일 열기
   (AH=3Dh) 하나로 양쪽을 다 본다 — 실제 게스트 호출 경로(스텁
   iret)를 그대로 탄다. *)
let test_int21_cf_reaches_the_caller () =
  let probe name =
    assemble
      (fun off ->
         mov_ah 0x3D ^ mov_al 0 ^ mov_dx off
         ^ int_ 0x21
         ^ "\x73\x05"  (* jnc have — 성공이면 CF=0 *)
         ^ "\xb8\x00\x00"  (* mov ax,0 — 실패 경로 *)
         ^ "\xeb\x03"  (* jmp done *)
         ^ "\xb8\x01\x00"  (* have: mov ax,1 *)
         ^ store_ax scratch ^ quit)
      name
  in
  let m = run_com ~mounts:[ ("Z.TXT", "z") ] (probe "QQ$\x00") in
  check "없는 파일이면 CF=1(jnc 안 탐)" (peek16 m scratch) 0;
  let m2 = run_com ~mounts:[ ("Z.TXT", "z") ] (probe "Z.TXT\x00") in
  check "있는 파일이면 CF=0(jnc 탐)" (peek16 m2 scratch) 1

let test_console_scrolls () =
  (* 화면이 넘치면 위로 밀려야 한다. 마지막 칸에 붙들어 두면 출력이
     통째로 사라진다. 30 줄을 찍고 첫 줄이 사라졌는지 본다. *)
  let line n = Printf.sprintf "L%02d\r\n" n in
  let text = String.concat "" (List.init 30 line) in
  let m =
    run_com
      (assemble
         (fun off -> mov_ah 0x09 ^ mov_dx off ^ int_ 0x21 ^ quit)
         (text ^ "$"))
  in
  check_s "첫 줄은 밀려 나갔다" (trim_right (screen_line m 0)) "L06";
  check_s "마지막 줄" (trim_right (screen_line m 23)) "L29"

(* ---------- INT 10h ---------- *)

let test_video_write_char () =
  let m =
    run_com
      (assemble
         (fun _ ->
           mov_ah 0x02 ^ mov_bx 0 ^ "\xb6\x02" (* mov dh,2 *)
           ^ "\xb2\x05" (* mov dl,5 *) ^ int_ 0x10
           ^ mov_ah 0x09 ^ mov_al (Char.code 'X') ^ mov_bl 0x07 ^ mov_cx 5
           ^ int_ 0x10 ^ quit)
         "")
  in
  check_s "AH=09 반복 쓰기" (trim_right (screen_line m 2)) "     XXXXX"

let test_video_scroll_clears () =
  let m =
    run_com
      (assemble
         (fun off ->
           mov_ah 0x09 ^ mov_dx off ^ int_ 0x21
           (* AL=0 은 창 전체 지우기 *)
           ^ mov_ah 0x06 ^ mov_al 0 ^ "\xb7\x07" (* mov bh,7 *)
           ^ mov_cx 0 ^ mov_dx 0x184F ^ int_ 0x10 ^ quit)
         "WIPE ME$")
  in
  check_s "AH=06 전체 지우기" (trim_right (screen_line m 0)) ""

(* ---------- 키보드 ---------- *)

let test_typed_keys_read_back () =
  let m = Dos_machine.create () in
  Dos_machine.load_com m
    (assemble
       (fun _ ->
         mov_ah 0 ^ int_ 0x16 ^ store_ax scratch
         ^ mov_ah 0 ^ int_ 0x16 ^ store_ax (scratch + 2) ^ quit)
       "");
  Dos_machine.type_string m "ab";
  Dos_machine.run m ~max_steps:100_000;
  check "첫 키 ASCII" (peek m scratch) (Char.code 'a');
  check "둘째 키 ASCII" (peek m (scratch + 2)) (Char.code 'b');
  check "첫 키 스캔 코드" (peek m (scratch + 1)) 0x1E

(* ---------- 장치 포트 ---------- *)

let test_dac_ports () =
  let m =
    run_com
      (assemble
         (fun _ ->
           mov_dx 0x3C8 ^ mov_al 5 ^ "\xee"          (* out dx,al *)
           ^ mov_dx 0x3C9 ^ mov_al 0x11 ^ "\xee"
           ^ mov_al 0x22 ^ "\xee" ^ mov_al 0x33 ^ "\xee"
           (* INT 10h AX=1015 로 되읽는다: DH=R CH=G CL=B *)
           ^ mov_ax 0x1015 ^ mov_bx 5 ^ int_ 0x10
           ^ store_cx scratch ^ store_dx (scratch + 2) ^ quit)
         "")
  in
  check "DAC 초록" (peek m (scratch + 1)) 0x22;
  check "DAC 파랑" (peek m scratch) 0x33;
  check "DAC 빨강" (peek m (scratch + 3)) 0x11

(* 게임 포트(201h): 조이스틱이 없다. 버튼 비트(4~7)는 0 이 눌림이라 1 로
   떠 있어야 하고, 축 비트(0~3)는 트리거 직후에도 0 이라 축을 세는 루프가
   바로 끝난다(ZZT 실측). *)
let test_game_port_without_joystick () =
  let m =
    run_com
      (assemble
         (fun _ ->
           mov_dx 0x201 ^ "\xee"                    (* out dx,al: 축 트리거 *)
           ^ "\xec" ^ store_ax scratch ^ quit)      (* in al,dx *)
         "")
  in
  check "버튼 넷이 떼어져 있다" (peek m scratch land 0xF0) 0xF0;
  check "축은 바로 방전된다" (peek m scratch land 0x0F) 0x00

let test_word_port_in_reads_two_bytes () =
  let m =
    run_com
      (assemble
         (fun _ -> mov_dx 0x1234 ^ "\xed" (* in ax,dx *) ^ store_ax scratch
                   ^ quit)
         "")
  in
  (* 아무도 없는 포트는 양쪽 다 0xFF 를 돌려준다 — 한 번만 읽으면
     상위 바이트가 0 이 된다. *)
  check "워드 IN 은 포트 두 개를 읽는다" (peek16 m scratch) 0xFFFF

(* ---------- BIOS 벡터 ---------- *)

(* 11h·12h·1Ah 는 서비스가 있어도 IVT 가 IRET 스텁을 가리켜 한 번도
   불리지 않았다. 레지스터를 미리 FFFFh 로 채워, 서비스가 안 돌면
   그 값이 남게 한다. *)
let test_bios_equipment_memory_clock () =
  let m =
    run_com
      (assemble
         (fun _ ->
            mov_ax 0xFFFF ^ int_ 0x11 ^ store_ax scratch
            ^ mov_ax 0xFFFF ^ int_ 0x12 ^ store_ax (scratch + 2)
            ^ "\xfa" (* cli: 틱이 그사이 오르지 않게 *)
            ^ mov_cx 0xFFFF ^ mov_dx 0xFFFF ^ mov_ax 0x0000 ^ int_ 0x1A
            ^ store_dx (scratch + 4) ^ store_cx (scratch + 6)
            ^ "\x31\xc0\x8e\xc0" (* xor ax,ax; mov es,ax *)
            ^ "\x26\xa1\x6c\x04" ^ store_ax (scratch + 8) (* mov ax,es:[046Ch] *)
            ^ "\x26\xa1\x6e\x04" ^ store_ax (scratch + 10)
            ^ mov_ah 0x01 ^ mov_cx 0x0012 ^ mov_dx 0x3456 ^ int_ 0x1A
            ^ "\x26\xa1\x6c\x04" ^ store_ax (scratch + 12)
            ^ "\x26\xa1\x6e\x04" ^ store_ax (scratch + 14)
            ^ quit)
         "")
  in
  check "INT 11h AX=장비 워드" (peek16 m scratch) 0x4021;
  check "INT 12h AX=640KB" (peek16 m (scratch + 2)) 640;
  check "INT 1Ah AH=00 DX=틱 하위" (peek16 m (scratch + 4)) (peek16 m (scratch + 8));
  check "INT 1Ah AH=00 CX=틱 상위" (peek16 m (scratch + 6)) (peek16 m (scratch + 10));
  check "INT 1Ah AH=01 이 틱 하위를 쓴다" (peek16 m (scratch + 12)) 0x3456;
  check "INT 1Ah AH=01 이 틱 상위를 쓴다" (peek16 m (scratch + 14)) 0x0012

let test_bios_clock_reads_rtc () =
  let m = Dos_machine.create () in
  Dos_machine.set_clock m ~year:1992 ~month:3 ~day:4 ~hour:13 ~minute:45 ~second:7;
  Dos_machine.load_com m
    (mov_cx 0xFFFF ^ mov_dx 0xFFFF ^ mov_ah 0x02 ^ int_ 0x1A
     ^ store_cx scratch ^ store_dx (scratch + 2) ^ sbb_ax_ax ^ store_ax (scratch + 4)
     ^ quit);
  Dos_machine.run m ~max_steps:100_000;
  check "INT 1Ah AH=02 CH:CL=13:45(BCD)" (peek16 m scratch) 0x1345;
  check "INT 1Ah AH=02 DH=07(BCD)" (peek m (scratch + 3)) 0x07;
  check "INT 1Ah AH=02 CF=0" (peek16 m (scratch + 4)) 0

(* INT 1Ah 를 가로채 옛 벡터로 넘겨도 AH=02 의 CF=0 이 호출자에게 간다.
   호출 전 CF=1 로 두어, 호출자 프레임의 FLAGS 가 그대로 돌아오면 남게 한다. *)
let carry_through_a_hook ~vector ~ah =
  let code =
    assemble
      (fun off ->
         let old = off + 5 in
         mov_ax (0x3500 lor vector) ^ int_ 0x21 ^ store_bx old ^ "\x8c\x06" ^ w (old + 2)
         ^ mov_dx off ^ mov_ax (0x2500 lor vector) ^ int_ 0x21
         ^ "\xf9" (* stc *) ^ mov_ah ah ^ int_ vector
         ^ sbb_ax_ax ^ store_ax scratch ^ quit)
      ((* hook: jmp far [cs:old] *) "\x2e\xff\x2e" ^ w 0 ^ "\x00\x00\x00\x00")
  in
  let hook_at = String.length code - 9 in
  let code =
    String.sub code 0 (hook_at + 3) ^ w (0x100 + hook_at + 5) ^ String.sub code (hook_at + 5) 4
  in
  peek16 (run_com code) scratch

let test_bios_clock_cf_through_a_hook () =
  check "훅을 지난 INT 1Ah AH=02 도 CF=0" (carry_through_a_hook ~vector:0x1A ~ah:0x02) 0

(* INT 15h(SeaBIOS src/system.c). 88h 는 1MB 위 메모리 0KB, 모르는
   기능은 CF=1·AH=86h. 각 호출 전 CF 와 AX 를 반대로 채워 둔다. *)
let test_bios_system_services () =
  let call ~cf ~ax =
    (if cf then "\xf9" else "\xf8") ^ mov_ax ax ^ int_ 0x15
  in
  let m =
    run_com
      (assemble
         (fun _ ->
            call ~cf:true ~ax:0x88FF ^ store_ax scratch ^ sbb_cx_cx ^ store_cx (scratch + 2)
            ^ call ~cf:false ~ax:0xC000 ^ store_ax (scratch + 4) ^ sbb_cx_cx ^ store_cx (scratch + 6)
            ^ call ~cf:false ~ax:0x8700 ^ store_ax (scratch + 8) ^ sbb_cx_cx ^ store_cx (scratch + 10)
            ^ call ~cf:false ~ax:0x4F1E ^ store_ax (scratch + 12) ^ sbb_cx_cx ^ store_cx (scratch + 14)
            ^ call ~cf:true ~ax:0x9002 ^ store_ax (scratch + 16) ^ sbb_cx_cx ^ store_cx (scratch + 18)
            ^ quit)
         "")
  in
  check "INT 15h AH=88h AX=0KB" (peek16 m scratch) 0;
  check "INT 15h AH=88h CF=0" (peek16 m (scratch + 2)) 0;
  check "INT 15h AH=C0h 는 지원 안 함(AH=86h)" (peek m (scratch + 5)) 0x86;
  check "INT 15h AH=C0h CF=1" (peek16 m (scratch + 6)) 0xFFFF;
  check "INT 15h AH=87h 는 지원 안 함(AH=86h)" (peek m (scratch + 9)) 0x86;
  check "INT 15h AH=87h CF=1" (peek16 m (scratch + 10)) 0xFFFF;
  check "INT 15h AH=4Fh 는 AX 를 그대로" (peek16 m (scratch + 12)) 0x4F1E;
  check "INT 15h AH=4Fh CF=1" (peek16 m (scratch + 14)) 0xFFFF;
  check "INT 15h AH=90h 는 AX 를 그대로" (peek16 m (scratch + 16)) 0x9002;
  check "INT 15h AH=90h 는 CF 를 그대로" (peek16 m (scratch + 18)) 0xFFFF;
  check "훅을 지난 INT 15h AH=88h 도 CF=0" (carry_through_a_hook ~vector:0x15 ~ah:0x88) 0;
  check "F000:FFFE 는 AT 모델 바이트" (Dos_machine.mem_read m 0xFFFFE) 0xFC

(* 스텁을 까는 쪽과 서비스를 고르는 쪽이 같은 벡터를 본다. *)
let test_every_host_vector_has_a_stub () =
  let m = Dos_machine.create () in
  for v = 0 to 255 do
    check (Printf.sprintf "벡터 %02Xh: 호스트 서비스와 스텁이 함께 있다" v)
      (Bool.to_int (Dos_bios.ivt_is_own_stub m v))
      (Bool.to_int (Option.is_some (Dos_bios.host_vector v)))
  done

(* ---------- 타이머 ---------- *)

let spin_program = "\xfb\xeb\xfe"          (* sti; jmp $ *)
let spin_no_int = "\xfa\xeb\xfe"           (* cli; jmp $ *)

(* 틱은 부팅 때 기준시각(08:00:00)으로 채워진다. 테스트는 그 뒤로 늘어난
   만큼을 본다. *)
let ticks_run program =
  let m = Dos_machine.create () in
  let boot = Dos_machine.tick_count m in
  Dos_machine.load_com m program;
  ignore (Dos_machine.run_until m ~max_steps:3_000_000 ~stop:(fun _ -> false));
  Dos_machine.tick_count m - boot

let test_timer_ticks () =
  check_true "타이머가 돈다" (ticks_run spin_program > 0)

let test_cli_holds_the_tick () =
  check "인터럽트를 막으면 틱이 안 들어온다" (ticks_run spin_no_int) 0

let test_pit_divisor_speeds_up_ticks () =
  (* 채널 0 을 분주비 0x1000 으로 — 기본 65536 보다 16 배 빠르다. *)
  let prog =
    assemble
      (fun _ ->
        mov_dx 0x43 ^ mov_al 0x36 ^ "\xee"
        ^ mov_dx 0x40 ^ mov_al 0x00 ^ "\xee" ^ mov_al 0x10 ^ "\xee"
        ^ "\xfb\xeb\xfe")
      ""
  in
  let fast = ticks_run prog in
  let normal = ticks_run spin_program in
  check_true
    (Printf.sprintf "분주비를 줄이면 틱이 빨라진다 (fast=%d normal=%d)" fast
       normal)
    (fast > normal * 4)

(* ---------- 화면 읽기 ---------- *)

let test_cp437_text () =
  let m =
    run_com
      (assemble
         (fun _ ->
           mov_ah 0x02 ^ mov_bx 0 ^ "\xb6\x00\xb2\x00" ^ int_ 0x10
           ^ mov_ah 0x09 ^ mov_al 0x02 ^ mov_bl 0x07 ^ mov_cx 1 ^ int_ 0x10
           ^ quit)
         "")
  in
  let line = List.hd (String.split_on_char '\n' (Dos_machine.screen_text_utf8 m)) in
  check_true "CP437 그림 문자가 산다"
    (String.length line > 0 && String.sub line 0 3 = "\xe2\x98\xbb")

(* 벡터 조회·DTA 조회는 결과를 ES:BX 로 돌려주고 DS 를 보존해야 한다.
   삼국지3 MAIN 의 그리기 루프가 DS 를 자기 데이터로 쓴 채 AH=35h 를
   부르는데, DS 가 갈리면 이후 그리기가 엉뚱한 세그먼트로 향한다(실측). *)
let test_get_vector_preserves_ds () =
  let m =
    run_com
      (assemble
         (fun _ ->
            mov_al 0x08 ^ mov_ah 0x35 ^ int_ 0x21 ^ mov_ax_es
            ^ store_ax scratch ^ store_bx (scratch + 2)
            ^ mov_ax_ds ^ store_ax (scratch + 4) ^ quit)
         "")
  in
  check "AH=35 ES=INT8 세그먼트(ROM)" (peek16 m scratch) 0xF000;
  check "AH=35 BX=INT8 오프셋" (peek16 m (scratch + 2)) 0x0040;
  check "AH=35 DS 보존" (peek16 m (scratch + 4)) 0x1000

let test_get_dta_preserves_ds () =
  let m =
    run_com
      (assemble
         (fun _ ->
            mov_ah 0x2F ^ int_ 0x21 ^ mov_ax_es ^ store_ax scratch
            ^ store_bx (scratch + 2) ^ mov_ax_ds ^ store_ax (scratch + 4)
            ^ quit)
         "")
  in
  (* ES:BX 의 평탄 주소가 PSP:0x80(기본 DTA) 이면 된다 — 세그먼트·
     오프셋을 어떻게 나눠 돌려주는지는 계약 밖이다. *)
  let flat = (peek16 m scratch lsl 4) + peek16 m (scratch + 2) in
  check "AH=2F ES:BX=기본 DTA" flat (psp_base + 0x80);
  check "AH=2F DS 보존" (peek16 m (scratch + 4)) 0x1000

let test_psp_both_ways () =
  let m =
    run_com
      (assemble
         (fun _ ->
            mov_bx 0 ^ mov_ah 0x51 ^ int_ 0x21 ^ store_bx scratch
            ^ mov_bx 0 ^ mov_ah 0x62 ^ int_ 0x21 ^ store_bx (scratch + 2) ^ quit)
         "")
  in
  check "AH=51 BX=PSP 세그먼트" (peek16 m scratch) 0x1000;
  check "AH=62 BX=PSP 세그먼트" (peek16 m (scratch + 2)) 0x1000

(* MS-DOS 4.0 표 안(6Ch 이하)이지만 이 DOS 가 아직 만들지 않은 기능:
   5Fh(네트워크 리디렉터). 6Ch 위 번호는 실기처럼 AL=0 으로 돌아가므로
   멈춤 시험에 쓰지 않는다. *)
let unmodeled_function = 0x5F

(* 기계는 그 INT 에서 멈추고, 다시 돌려도 같은 자리에서 멈춘다. *)
let test_unknown_function_stops () =
  let m = Dos_machine.create () in
  Dos_machine.load_com m (mov_ah unmodeled_function ^ int_ 0x21 ^ quit);
  let stop () =
    match Dos_machine.run m ~max_steps:1000 with
    | () -> None
    | exception Cpu86.Unsupported msg -> Some msg
  in
  let first = stop () in
  check_s "AH=5F 는 Unsupported 로 멈춘다"
    (Option.value first ~default:"(멈추지 않음)") "INT 21h AH=5Fh AL=00h @1000:0102";
  check "IP 는 INT 21h 에 있다" (Cpu86.dump_ip m.Dos_state.cpu) 0x0102;
  check_true "다시 돌려도 같은 자리에서 멈춘다" (stop () = first);
  check_true "프로그램은 끝나지 않았다" (not (Dos_machine.exited m))

(* INT 21h 를 가로채 옛 벡터로 넘기는 프로그램: 멈추는 자리는 옛 벡터가
   가리키는 ROM 스텁의 INT 다. 다시 돌려도 거기서 멈춘다. *)
let test_unknown_function_stops_behind_a_hook () =
  let code =
    assemble
      (fun off ->
         let hook = off and old = off + 5 in
         mov_ax 0x3521 ^ int_ 0x21 ^ store_bx old ^ "\x8c\x06" ^ w (old + 2)
         ^ mov_dx hook ^ mov_ax 0x2521 ^ int_ 0x21
         ^ mov_ah unmodeled_function ^ int_ 0x21 ^ quit)
      ((* hook: jmp far [cs:old] *) "\x2e\xff\x2e" ^ w 0 ^ (* old *) "\x00\x00\x00\x00")
  in
  (* [assemble] 은 데이터 오프셋을 넘기므로 hook 의 피연산자를 고친다. *)
  let hook_at = String.length code - 9 in
  let code =
    String.sub code 0 (hook_at + 3) ^ w (0x100 + hook_at + 5) ^ String.sub code (hook_at + 5) 4
  in
  let m = Dos_machine.create () in
  Dos_machine.load_com m code;
  let stop () =
    match Dos_machine.run m ~max_steps:1000 with
    | () -> None
    | exception Cpu86.Unsupported msg -> Some msg
  in
  let first = stop () in
  let cpu = m.Dos_state.cpu in
  let at = (Cpu86.seg cpu 1 * 16) + Cpu86.dump_ip cpu in
  check_s "훅 뒤의 AH=5F 도 멈춘다"
    (Option.value first ~default:"(멈추지 않음)")
    (* AL 은 앞의 mov ax,2521h 가 남긴 21h 다. *)
    (Printf.sprintf "INT 21h AH=5Fh AL=21h @f000:%04x" (Cpu86.dump_ip cpu));
  check "ROM 스텁에서 멈춘다" (Cpu86.seg cpu 1) 0xF000;
  check "그 자리는 INT 명령이다" (Dos_machine.mem_read m at) 0xCD;
  check_true "다시 돌려도 같은 자리에서 멈춘다" (stop () = first);
  check_true "프로그램은 끝나지 않았다" (not (Dos_machine.exited m))

let () =
  test_psp_both_ways ();
  test_unknown_function_stops ();
  test_unknown_function_stops_behind_a_hook ();
  test_print_string ();
  test_version ();
  test_get_vector_preserves_ds ();
  test_get_dta_preserves_ds ();
  test_clock_is_deterministic ();
  test_date ();
  test_memory_allocation ();
  test_file_round_trip ();
  test_find_first_next ();
  test_flush_then_input ();
  test_key_names ();
  test_screen_digest_follows_the_screen ();
  test_input_requests_count_empty_reads ();
  test_direct_ring_poll_counts_as_request ();
  test_int16_ah01_reports_key_via_zf ();
  test_int21_cf_reaches_the_caller ();
  test_named_key_reaches_guest ();
  test_dup_shares_position ();
  test_console_scrolls ();
  test_video_write_char ();
  test_video_scroll_clears ();
  test_typed_keys_read_back ();
  test_dac_ports ();
  test_game_port_without_joystick ();
  test_word_port_in_reads_two_bytes ();
  test_timer_ticks ();
  test_cli_holds_the_tick ();
  test_pit_divisor_speeds_up_ticks ();
  test_cp437_text ();
  test_bios_equipment_memory_clock ();
  test_bios_clock_reads_rtc ();
  test_bios_clock_cf_through_a_hook ();
  test_bios_system_services ();
  test_every_host_vector_has_a_stub ();
  if !failed = 0 then print_endline "dos 표면: all passed"
  else begin
    Printf.eprintf "dos 표면: %d failures\n%!" !failed;
    exit 1
  end
