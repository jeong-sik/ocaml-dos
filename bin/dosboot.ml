(* DOS 부트 하네스 — COM/EXE 이미지를 기계에 싣고 돌려 화면을 내놓는다.
   판정 재료: exit_code, 화면 텍스트, 검지 않은 픽셀 수, PPM 파일.

   진단은 전부 여기에 있다. 라이브러리는 환경 변수를 읽지 않는다 —
   읽으면 같은 입력이 같은 실행이라는 계약이 깨지고 테스트가 흔들린다. *)

(* 내장 데모: "Hello, DOS!" 를 teletype 으로 찍고 AH=4Ch 로 끝낸다.
   org 0x100 어셈블 결과. *)
let hello_com () =
  String.concat ""
    [ "\xb4\x0e";        (* mov ah,0Eh *)
      "\xb3\x07";        (* mov bl,07h — 글자색 흰색 *)
      "\xbe\x15\x01";    (* mov si,0x115 (msg) *)
      "\xac";            (* lodsb (0x107) *)
      "\x08\xc0";        (* or al,al *)
      "\x74\x04";        (* jz done(0x110) *)
      "\xcd\x10";        (* int 10h *)
      "\xeb\xf7";        (* jmp 0x107 *)
      "\xb8\x00\x4c";    (* mov ax,4C00h *)
      "\xcd\x21";        (* int 21h *)
      "Hello, DOS!\000" ]

(* EGA 16색 데모: 모드 0Dh 를 세우고 320x200 을 스무 칸짜리 색 띠
   열여섯으로 채운다. 픽셀마다 INT 10h AH=0Ch 을 부르므로 명령이 오십만
   개 넘게 든다 — `--steps 2000000` 쯤 줘야 끝까지 간다. *)
let ega_com () =
  String.concat ""
    [ "\xb8\x0d\x00";      (* mov ax,000Dh *)
      "\xcd\x10";           (* int 10h *)
      "\x31\xd2";           (* xor dx,dx        — y *)
      "\x31\xc9";           (* xor cx,cx        — x *)
      "\x89\xc8";           (* mov ax,cx *)
      "\xb3\x14";           (* mov bl,20 *)
      "\xf6\xf3";           (* div bl           — al = x/20 = 색 *)
      "\xb4\x0c";           (* mov ah,0Ch *)
      "\xb7\x00";           (* mov bh,0 *)
      "\xcd\x10";           (* int 10h *)
      "\x41";                 (* inc cx *)
      "\x81\xf9\x40\x01";  (* cmp cx,320 *)
      "\x72\xed";           (* jb  x 루프 *)
      "\x42";                 (* inc dx *)
      "\x81\xfa\xc8\x00";  (* cmp dx,200 *)
      "\x72\xe4";           (* jb  y 루프 *)
      "\xb8\x00\x4c";      (* mov ax,4C00h *)
      "\xcd\x21" ]           (* int 21h *)

(* --unserved: 이 기계가 받지 못한 INT 호출을 (갈래, 벡터, AH) 로 묶어 센다.
   AL 은 처음 본 순서대로 남긴다. *)
let unserved_tally () =
  let tally = Hashtbl.create 16 in
  let record kind ~vector ~ax =
    let key = (kind, vector, ax lsr 8) and al = ax land 0xff in
    let count, als = Option.value (Hashtbl.find_opt tally key) ~default:(0, []) in
    Hashtbl.replace tally key (count + 1, if List.mem al als then als else als @ [ al ])
  in
  let kind_name = function
    | Dos_state.No_function -> "no-function"
    | Dos_state.Iret_stub -> "iret-stub"
  in
  let print () =
    Hashtbl.fold (fun k v acc -> (k, v) :: acc) tally []
    |> List.sort compare
    |> List.iter (fun ((kind, vector, ah), (count, als)) ->
        Printf.eprintf "UNSERVED %s INT %02xh AH=%02xh x%d AL=%s\n%!" (kind_name kind)
          vector ah count (String.concat "," (List.map (Printf.sprintf "%02x") als)))
  in
  (record, print)

let read_file path =
  let ic = open_in_bin path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic;
  s

(* 정시 주입 — 게스트가 키를 "묻는" 방식이 무엇이든 상관없이 그 스텝에
   키를 링에 넣는다. INT 16h 를 안 부르고 BIOS 링(0x40:0x1A/0x1C)을
   직접 폴링하는 게임은 굶주림 신호를 주지 않아 --keys 로는 못 넣는다
   (삼국지3 "아무 키나" 대기 실측). *)
let parse_feed spec =
  List.filter_map
    (fun h ->
      if h = "" then None
      else
        match String.index_opt h '@' with
        | None ->
          prerr_endline ("bad feed " ^ h ^ " (want hex@step like 1c0d@4000000)");
          None
        | Some i ->
          let body = String.sub h 0 i in
          let at =
            int_of_string_opt (String.sub h (i + 1) (String.length h - i - 1))
          in
          match (int_of_string_opt ("0x" ^ body), at) with
          | Some w, Some n -> Some (w, n)
          | _ ->
            prerr_endline ("bad feed " ^ h ^ " (want hex@step like 1c0d@4000000)");
            None)
    (String.split_on_char ',' spec)

(* --press / --wait: 화면을 보고 키를 넣는 시나리오 단계. 스텝 수를
   적지 않으니 코어 타이밍이 바뀌어도 같은 화면을 거쳐 간다
   (Dos_scenario). 한 단계(키 하나, 기다림 하나)의 상한이다. *)
let scenario_budget = 50_000_000

let parse_region spec =
  match List.map int_of_string_opt (String.split_on_char ',' spec) with
  | [ Some x; Some y; Some w; Some h ] -> Some { Dos_scenario.x; y; w; h }
  | _ -> None

let usage_exit what spec want =
  Printf.eprintf "bad %s %s (want %s)\n%!" what spec want;
  exit 2

let parse_keys spec =
  List.filter_map
    (fun h ->
      if h = "" then None
      else begin
        let body, at =
          match String.index_opt h '@' with
          | Some i ->
            (String.sub h 0 i,
             int_of_string (String.sub h (i + 1) (String.length h - i - 1)))
          | None -> (h, 0)
        in
        match int_of_string_opt ("0x" ^ body) with
        | Some w -> Some { Dos_machine.word = w; not_before = at }
        | None ->
          prerr_endline
            ("bad key " ^ h ^ " (want hex[@step] like 1c0d or 4d00@40000)");
          None
      end)
    (String.split_on_char ',' spec)

let parse_pair spec what =
  match String.index_opt spec '=' with
  | Some i ->
    Some
      (String.sub spec 0 i,
       String.sub spec (i + 1) (String.length spec - i - 1))
  | None ->
    prerr_endline ("bad --" ^ what ^ " " ^ spec ^ " (want NAME=PATH)");
    None

let hex s =
  let s = if String.length s > 2 && String.sub s 0 2 = "0x" then s else "0x" ^ s in
  int_of_string s

(* --audio-out 이 표본을 파일로 흘리는 간격(machine step). 표본이 메모리에
   쌓이지 않게 하는 값일 뿐 결과는 같다. *)
let audio_flush_steps = 100_000

let () =
  let cpu = ref None in
  let com = ref "" and exe = ref "" and demo = ref "" and steps = ref 100000
  and out = ref "/tmp/dosboot" and mounts = ref [] and trace = ref 0
  and keys = ref "" and typed = ref "" and utf8 = ref false
  and dump = ref "" and int_trace = ref false and saves = ref []
  and unserved = ref false
  and snap_every = ref 0
  and glyph_max = ref 0 and glyph_rec = ref 0
  and mouse = ref "" and clock = ref "" and feed = ref "" in
  let scenario = ref [] and digests = ref [] and args = ref "" and cpu_mhz = ref None
  and mpu401 = ref false and sound_blaster = ref false and sb_model = ref Dos_sb.Sb2
  and tandy_sound = ref false and lpt_dac = ref None and gus = ref false
  and audio_out = ref "" and stereo = ref false and midi = ref None and midi_dir = ref "" in
  Arg.parse
    [ ("--com", Arg.Set_string com, "PATH  COM 이미지 실행");
      ("--exe", Arg.Set_string exe, "PATH  MZ EXE 이미지 실행");
      ("--args", Arg.Set_string args,
       "TEXT  명령줄 인자 — 프로그램 이름 뒤에 공백 하나와 TEXT 를 친 것처럼 넘긴다");
      ("--demo", Arg.Set_string demo,
       "NAME  내장 데모 — hello(텍스트) 또는 ega(모드 0Dh 색 띠, \
        --steps 2000000 필요)");
      ("--mount", Arg.String (fun m -> mounts := m :: !mounts),
       "NAME=PATH  게스트에 파일 마운트 (INT 21h open 대상)");
      ("--save", Arg.String (fun m -> saves := m :: !saves),
       "NAME=PATH  끝난 뒤 게스트가 쓴 파일을 호스트로 꺼낸다");
      ("--steps", Arg.Int (fun n -> steps := n), "N  최대 machine step 수 (입력 대기·idle 포함)");
      ("--cpu", Arg.String (fun s ->
         match Cpu_flag.parse s with
         | Ok model -> cpu := Some model
         | Error e ->
           prerr_endline e;
           exit 2),
       "286|386  CPU 모델 (기본 286). 386 이면 32 비트 레지스터·FS·GS·0Fh 명령이 돈다");
      ("--feed", Arg.Set_string feed,
       "HEX@STEP,..  그 스텝에 무조건 키를 넣는다 — 굶주림 대기 없이");
      ("--press", Arg.String (fun spec ->
         scenario := Dos_scenario.Press
             { what = "--press " ^ spec; keys = String.split_on_char ',' spec;
               budget = scenario_budget } :: !scenario),
       "KEY,KEY,..  키 이름을 하나씩 넣고, 게임이 다시 키를 묻고 화면이 멈출 \
        때까지 기다린다 (예: enter,1,0,1,8,3)");
      ("--wait", Arg.String (fun spec ->
         let want = "X,Y,W,H=MD5" in
         match String.index_opt spec '=' with
         | None -> usage_exit "--wait" spec want
         | Some i ->
           (match parse_region (String.sub spec 0 i) with
            | None -> usage_exit "--wait" spec want
            | Some region ->
              let digest = String.sub spec (i + 1) (String.length spec - i - 1) in
              scenario := Dos_scenario.Wait_for
                  { what = "--wait " ^ spec; region; digest; budget = scenario_budget }
                          :: !scenario)),
       "X,Y,W,H=MD5  프레임의 그 영역이 그 digest 가 될 때까지 돌린다");
      ("--digest", Arg.String (fun spec ->
         match parse_region spec with
         | Some r -> digests := r :: !digests
         | None -> usage_exit "--digest" spec "X,Y,W,H"),
       "X,Y,W,H  끝난 뒤 그 영역의 digest 를 --wait 인자 모양으로 찍는다");
      ("--keys", Arg.Set_string keys,
       "HEX[@STEP],..  키 워드 — (스캔 lsl 8) lor ASCII. @STEP 는 그 스텝 \
        전에는 넣지 않는다는 예약 (예: 4d00@5000000)");
      ("--type", Arg.Set_string typed,
       "TEXT  글자를 차례로 입력 (US 자판 스캔 코드)");
      ("--mouse", Arg.Set_string mouse, "X,Y,BUTTONS  마우스를 붙이고 위치를 준다");
      ("--cpu-mhz", Arg.Float (fun f -> cpu_mhz := Some f),
       "MHZ  CPU 속도(8086 사이클 기준, 기본 4.77). PIT 정수배로 맞춘다");
      ("--sound-blaster", Arg.Set sound_blaster,
       "  Sound Blaster 2.0 을 꽂는다(220h, IRQ 7, DMA 1). 다른 모델은 --sb-model 로 고른다");
      ("--sb-model",
       Arg.Symbol
         ( List.map fst Dos_sb.model_names,
           fun s ->
             Option.iter
               (fun m -> sb_model := m; sound_blaster := true)
               (List.assoc_opt s Dos_sb.model_names) ),
       "  꽂을 Sound Blaster 를 고르고 꽂는다: 2 는 SB 2.0(--sound-blaster 와 같다), pro2 는 \
        SB Pro 2(DSP 3.02, CT1345 믹서, 스테레오, OPL3), 16 은 SB16(DSP 4.05, 16비트 DMA 5, \
        OPL3)");
      ("--clock", Arg.Set_string clock,
       "Y-M-D,H:M:S  게스트가 보는 기준시각 (기본 1990-1-1,8:0:0)");
      ("--out", Arg.Set_string out, "PREFIX  PPM 덤프 접두어");
      ("--snap-every", Arg.Set_int snap_every,
       "  N 스텝마다 현재 프레임을 PREFIX_NNNNN.ppm 으로 덤프");
      ("--utf8", Arg.Set utf8, "  화면을 코드 페이지 437 그대로 출력");
      ("--trace", Arg.Int (fun n -> trace := n), "N  N 스텝마다 CS:IP 추적");
      ("--int-trace", Arg.Set int_trace, "  INT 명령을 만날 때마다 기록");
      ("--unserved", Arg.Set unserved, "  이 기계가 받지 못한 INT 호출을 끝에 센다(stderr)");
      ("--glyph-trace", Arg.String (fun s ->
         match String.split_on_char ',' s with
         | [ mx; rec_ ] ->
           (match int_of_string_opt mx, int_of_string_opt rec_ with
            | Some a, Some b -> glyph_max := a; glyph_rec := b
            | _ -> prerr_endline "bad --glyph-trace (want MAX,RECSIZE)")
         | _ -> prerr_endline "bad --glyph-trace (want MAX,RECSIZE)"),
       "  INT 21h AH=42 seek 중 폰트 글리프 요청(offset = idx*RECSIZE+base 패턴) 기록");
      ("--dump", Arg.Set_string dump, "ADDR,LEN  끝난 뒤 물리 메모리 덤프");
      ("--mpu401", Arg.Set mpu401,
       "  330h 에 MPU-401(UART 전용)을 꽂는다. --midi 가 없으면 MIDI 바이트는 버린다");
      ("--midi",
       Arg.Symbol (List.map fst Midi_data.kinds, fun s -> midi := List.assoc_opt s Midi_data.kinds),
       "  MIDI 음원을 고른다(RFC 0009). gm 은 --midi-dir 의 .sf2 하나로 General MIDI 를, \
        mt32 는 MT32_CONTROL.ROM·MT32_PCM.ROM(없으면 CM32L_CONTROL.ROM·CM32L_PCM.ROM)으로 \
        MT-32 를 낸다. 330h 에 MPU-401 을 꽂고, SB 의 MIDI 도 이 음원으로 간다. --audio-out 이 없으면 시작하지 않는다");
      ("--midi-dir", Arg.Set_string midi_dir, "DIR  --midi 의 음원 데이터가 든 폴더");
      ("--tandy-sound", Arg.Set tandy_sound,
       "  C0h·C1h 에 Tandy·PCjr 의 3음 칩(SN76496)을 꽂는다. SB16 과 함께 쓸 수 없다(RFC 0008)");
      ("--lpt-dac",
       Arg.Symbol
         ( List.map fst Dos_lpt_dac.kind_names,
           fun s -> lpt_dac := List.assoc_opt s Dos_lpt_dac.kind_names ),
       "  LPT1(378h)에 DAC 를 꽂는다: covox 는 Covox Speech Thing, disney 는 Disney Sound \
        Source(16칸 FIFO, 7kHz)(RFC 0008)");
      ("--gus", Arg.Set gus,
       "  240h 에 Gravis UltraSound(IRQ 5, DMA 3)를 꽂고 ULTRASND 를 둔다. 음색 파일(*.PAT)은 \
        C:\\ULTRASND\\MIDI 에 직접 넣는다(RFC 0008)");
      ("--audio-out", Arg.Set_string audio_out,
       "FILE  소리를 WAV(49716Hz, 16비트, 기본 모노)로 쓴다(RFC 0006)");
      ("--stereo", Arg.Set stereo,
       "  --audio-out 의 WAV 를 스테레오(왼쪽·오른쪽)로 쓴다(RFC 0008)") ]
    (fun _ -> ())
    "dosboot — DOS 이미지 실행 하네스";
  let speed =
    match !cpu_mhz with
    | None -> Dos_ports.pc_speed
    | Some mhz -> (
      match Dos_ports.speed_of_mhz mhz with
      | Ok speed ->
        Printf.eprintf "cpu: %.2f MHz (8086 cycles)\n"
          (float_of_int (Dos_ports.speed_hz speed) /. 1e6);
        speed
      | Error e ->
        prerr_endline ("bad --cpu-mhz: " ^ e);
        exit 2)
  in
  (* 요청한 음원을 낼 수 없으면 부팅 전에 멈춘다(RFC 0009) *)
  let midi =
    (* the data is read only when it will be heard *)
    if Option.is_some !midi && !audio_out = "" then begin
      prerr_endline "--midi needs --audio-out: the module is heard only there";
      exit 2
    end;
    match Midi_data.of_flags ~known:Midi_mt32_known.roms !midi ~dir:!midi_dir with
    | Ok device -> device
    | Error e ->
      prerr_endline e;
      exit 2
  in
  let sound_blaster = if !sound_blaster then Some !sb_model else None in
  (match Dos_machine.check_sound_cards ~tandy_sound:!tandy_sound ~sound_blaster with
   | Ok () -> ()
   | Error e ->
     prerr_endline ("--tandy-sound: " ^ e);
     exit 2);
  let m =
    Dos_machine.create ?model:!cpu ~speed ~mpu401:(!mpu401 || Option.is_some midi) ~tandy_sound:!tandy_sound
      ?lpt_dac:!lpt_dac ~gus:!gus ?midi:(Option.bind midi Midi_synth.kind)
      ?sound_blaster ()
  in
  let record_unserved, print_unserved = unserved_tally () in
  if !unserved then Dos_machine.on_unserved m record_unserved;
  (match String.split_on_char ',' !clock with
   | [ date; time ] ->
     (match (String.split_on_char '-' date, String.split_on_char ':' time) with
      | [ y; mo; d ], [ h; mi; s ] ->
        Dos_machine.set_clock m ~year:(int_of_string y) ~month:(int_of_string mo)
          ~day:(int_of_string d) ~hour:(int_of_string h)
          ~minute:(int_of_string mi) ~second:(int_of_string s)
      | _ -> prerr_endline "bad --clock (want Y-M-D,H:M:S)")
   | _ -> if !clock <> "" then prerr_endline "bad --clock (want Y-M-D,H:M:S)");
  (match String.split_on_char ',' !mouse with
   | [ x; y; b ] ->
     Dos_machine.attach_mouse m;
     Dos_machine.set_mouse m ~x:(int_of_string x) ~y:(int_of_string y)
       ~buttons:(int_of_string b)
   | _ -> if !mouse <> "" then prerr_endline "bad --mouse (want X,Y,BUTTONS)");
  List.iter
    (fun spec ->
      match parse_pair spec "mount" with
      | Some (name, path) ->
        (match Dos_machine.mount_file m name (read_file path) with
         | Ok () -> ()
         | Error e -> prerr_endline ("bad --mount " ^ e); exit 2)
      | None -> ())
    (List.rev !mounts);
  (* COMMAND.COM 이 넘기는 꼬리는 이름 바로 뒤의 공백부터다 *)
  let tail = if !args = "" then "" else " " ^ !args in
  if !demo = "hello" then Dos_machine.load_com m (hello_com ())
  else if !demo = "ega" then Dos_machine.load_com m (ega_com ())
  else if !com <> "" then
    Dos_machine.load_com ~name:(Filename.basename !com) ~tail m (read_file !com)
  else if !exe <> "" then
    Dos_machine.load_exe ~name:(Filename.basename !exe) ~tail m (read_file !exe)
  else begin
    prerr_endline "need --demo hello|ega or --com PATH or --exe PATH";
    exit 2
  end;
  String.iter (fun c -> Dos_machine.push_ascii m c) !typed;
  (* --audio-out: 표본을 도는 동안 파일로 흘리고, 끝에서 WAV 머리의 길이
     칸을 고친다. 표본률은 RFC 0006 의 추천값이다. *)
  let audio =
    if !audio_out = "" then None
    else begin
      let rate = Dos_audio.opl2_rate in
      let channels = if !stereo then Dos_audio.Stereo else Dos_audio.Mono in
      Dos_machine.start_audio ~channels ?midi m ~rate;
      let oc = open_out_bin !audio_out in
      output_bytes oc (Dos_audio.wav_header ~channels ~rate ~data_bytes:0);
      Some (oc, channels, rate, ref 0)
    end
  in
  let flush_audio () =
    match audio with
    | None -> ()
    | Some (oc, _, _, written) ->
      (match Dos_machine.take_audio m with
       | Some b ->
         output_bytes oc b;
         written := !written + Bytes.length b
       | None -> ())
  in
  let feeds = Queue.create () in
  List.iter (fun (w, at) -> Queue.push (w, at) feeds) (parse_feed !feed);
  let feed_at mm n =
    (match Queue.peek_opt feeds with
     | Some (w, at) when n >= at ->
       ignore (Queue.pop feeds);
       Dos_machine.push_key mm w;
       Printf.eprintf "FEED %04x @step %d\n%!" w n
     | _ -> ())
  in
  let on_step mm n =
    feed_at mm n;
    if n mod audio_flush_steps = 0 then flush_audio ();
    let c = Dos_machine.cpu_of mm in
    let pc = ((Cpu86.seg c 1 lsl 4) + Cpu86.dump_ip c) land 0xfffff in
    let op = Dos_machine.mem_read mm pc in
    if !trace > 0 && n mod !trace = 0 then
      Printf.eprintf
        "T %07d cs=%04x ip=%04x pc=%05x op=%02x sp=%04x ss=%04x ds=%04x \
         es=%04x bx=%04x dx=%04x\n%!"
        n (Cpu86.seg c 1) (Cpu86.dump_ip c) pc op (Cpu86.reg16 c 4)
        (Cpu86.seg c 2) (Cpu86.seg c 3) (Cpu86.seg c 0) (Cpu86.reg16 c 3)
        (Cpu86.reg16 c 2);
    if !int_trace && op = 0xCD then
      Printf.eprintf
        "INT %02x ah=%02x al=%02x @%04x:%04x bx=%04x cx=%04x dx=%04x ds=%04x\n%!"
        (Dos_machine.mem_read mm (pc + 1))
        (Cpu86.reg8 c 4) (Cpu86.reg8 c 0) (Cpu86.seg c 1) (Cpu86.dump_ip c)
        (Cpu86.reg16 c 3) (Cpu86.reg16 c 1) (Cpu86.reg16 c 2) (Cpu86.seg c 3);
    (* --glyph-trace MAX,RECSIZE: INT 21h AH=42(seek) 호출 중 오프셋이
       idx*RECSIZE+2 패턴(삼국지3 all_font.16p: 레코드 30B, 코드 2B)이면
       화면이 그리는 글리프 요청으로 보고 기록한다. 삼국지3 진단 실측:
       폰트는 파일에서 직접 seek+read 하므로 이 지점이 곧 화면 텍스트. *)
    (if !glyph_max > 0 && op = 0xCD
       && Dos_machine.mem_read mm (pc + 1) = 0x21
       && Cpu86.reg8 c 4 = 0x42 then begin
       let off = (Cpu86.reg16 c 1 lsl 16) + Cpu86.reg16 c 2 in
       if off >= 2 && off <= !glyph_max && (off - 2) mod !glyph_rec = 0 then
         Printf.eprintf "GLYPHSEEK off=%d idx=%d\n%!" off ((off - 2) / !glyph_rec)
     end);
    (* --snap-every N: 현재 프레임을 주기적으로 남긴다 — 화면 전이 추적.
       최종 프레임은 --out 이 쓴다. *)
    (if !snap_every > 0 && n > 0 && n mod !snap_every = 0 then begin
       let path =
         Printf.sprintf "%s_%06d.ppm" (Filename.remove_extension !out) (n / !snap_every)
       in
       let oc = open_out_bin path in
       output_string oc (Dos_machine.frame_ppm m);
       close_out oc
     end);
  in
  let on_key w n = Printf.eprintf "KEY %04x @step %d\n%!" w n in
  (* 시나리오가 먼저 돌고, --steps 는 그 뒤에 --keys/--feed 와 함께 돈다.
     시나리오만 볼 때는 --steps 0. 실패한 단계 뒤로는 더 돌리지 않는다 —
     화면과 덤프는 멈춘 자리의 것이다. *)
  let scenario_ok =
    match List.rev !scenario with
    | [] -> true
    | steps ->
      (try
         match Dos_scenario.run m steps with
         | Ok n ->
           Printf.printf "scenario: %d steps in %d machine steps\n%!" (List.length steps) n;
           true
         | Error f ->
           Printf.eprintf "SCENARIO FAIL: %s\n%!" (Dos_scenario.failure_to_string f);
           false
       with Cpu86.Unsupported msg ->
         Printf.eprintf "UNSUPPORTED: %s\n%!" msg;
         false)
  in
  (if scenario_ok then
     try
       ignore
         (Dos_machine.run_with_keys ~on_step ~on_key m ~max_steps:!steps
            ~keys:(parse_keys !keys))
     with Cpu86.Unsupported msg -> Printf.eprintf "UNSUPPORTED: %s\n%!" msg);
  if !unserved then print_unserved ();
  (match audio with
   | None -> ()
   | Some (oc, channels, rate, written) ->
     flush_audio ();
     seek_out oc 0;
     output_bytes oc (Dos_audio.wav_header ~channels ~rate ~data_bytes:!written);
     close_out oc;
     Printf.printf "audio %s: %d frames, clipped %d\n" !audio_out
       (!written / Dos_audio.frame_bytes channels)
       (Option.value ~default:0 (Dos_machine.audio_clipped m));
     match (midi, Dos_machine.midi_dropped m) with
     | Some _, Some d ->
       Printf.printf "midi dropped: sysex %d, data bytes %d, queue full %d\n" d.sysex d.data_bytes d.queue_full
     | None, (Some _ | None) | Some _, None -> ());
  let c = Dos_machine.cpu_of m in
  let fw, fh = Dos_machine.frame_dims m in
  Printf.printf "mode=%02xh frame=%dx%d\n%!" (Dos_machine.video_mode m) fw fh;
  Printf.printf "exited=%b code=%d halted=%b cs=%04x ip=%04x ticks=%d\n%!"
    (Dos_machine.exited m) (Dos_machine.exit_code m) (Dos_machine.halted m)
    (Cpu86.seg c 1) (Cpu86.dump_ip c) (Dos_machine.tick_count m);
  print_string
    (if !utf8 then Dos_machine.screen_text_utf8 m else Dos_machine.screen_text m);
  let rgb = Dos_machine.frame_rgb m in
  let nonblack = ref 0 in
  String.iteri
    (fun i ch ->
      if i mod 3 = 0
         && (Char.code ch > 8 || Char.code rgb.[i + 1] > 8
             || Char.code rgb.[i + 2] > 8)
      then incr nonblack)
    rgb;
  Printf.printf "nonblack=%d\n" !nonblack;
  List.iter
    (fun (r : Dos_scenario.region) ->
      Printf.printf "digest %d,%d,%d,%d=%s\n" r.x r.y r.w r.h
        (Option.value (Dos_scenario.region_digest m r) ~default:"outside-the-frame"))
    (List.rev !digests);
  (match String.split_on_char ',' !dump with
   | [ a; n ] when !dump <> "" ->
     let a0 = hex a and len = hex n in
     for row = 0 to (len - 1) / 16 do
       Printf.eprintf "mem %05x:" (a0 + (row * 16));
       for j = 0 to 15 do
         Printf.eprintf " %02x"
           (Dos_machine.mem_read m ((a0 + (row * 16) + j) land 0xfffff))
       done;
       Printf.eprintf "\n%!"
     done
   | _ -> if !dump <> "" then prerr_endline "bad --dump (want ADDR,LEN)");
  List.iter
    (fun spec ->
      match parse_pair spec "save" with
      | Some (name, path) ->
        (match Dos_machine.read_mounted m name with
         | Some data ->
           let oc = open_out_bin path in
           output_string oc data;
           close_out oc;
           Printf.printf "saved %s -> %s (%d bytes)\n" name path
             (String.length data)
         | None -> Printf.eprintf "no such guest file: %s\n%!" name)
      | None -> ())
    (List.rev !saves);
  let oc = open_out_bin (!out ^ ".ppm") in
  output_string oc (Dos_machine.frame_ppm m);
  close_out oc;
  Printf.printf "wrote %s.ppm\n" !out;
  if not scenario_ok then exit 1
