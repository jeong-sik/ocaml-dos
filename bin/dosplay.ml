(* 터미널에서 DOS 프로그램을 한다. 화면은 Kitty 그래픽 프로토콜로 그리고,
   키는 Kitty 키보드 프로토콜(disambiguate), 마우스는 SGR 픽셀 모드로
   받는다. Ghostty·kitty 처럼 두 프로토콜을 아는 터미널이 대상이다. F12 로
   끝낸다.

   기계는 벽시계에 맞춰 돈다: 흐른 시간만큼의 CPU 사이클(기본 4.77MHz, [--cpu-mhz] 로 바꾼다)을
   돌리고, 화면은 그 사이에 초당 [--fps] 번까지 그린다. 터미널이 늦으면
   프레임을 건너뛸 뿐 게스트 시간은 밀리지 않는다. 호스트가 에뮬레이션
   자체를 못 따라가면 느려질 뿐 빨라지지는 않는다. 바뀐 프레임만 보낸다. *)

(* 기계가 자기 CPU 속도를 안다. 스냅숏을 되살리면 저장된 속도로 바뀌므로
   사이클을 초로 바꿀 때마다 지금 기계에게 묻는다. *)
let cpu_hz m = Dos_ports.cpu_hz m.Dos_state.ports

let default_fps = 30

(* RFC 0006 의 추천 표본률. 재생기 명령에도 같은 값을 준다. *)
let audio_rate = Dos_audio.opl2_rate

(* 재생기가 못 따라올 때 들고 있는 프레임: 0.25초. 넘치면 오래된 것부터
   버린다. 소리가 화면보다 이만큼 넘게 늦지 않는다. *)
let audio_queue_frames = audio_rate / 4

(* 게스트가 벽시계보다 이만큼(초) 넘게 뒤처지면 그 빚은 버린다. 호스트가
   잠깐 멈춘 뒤 게스트를 한꺼번에 몰아 돌리지 않기 위해서다. *)
let max_lag = 0.25

(* ESC 한 바이트가 이만큼의 프레임 동안 뒤따르는 바이트 없이 남으면 Esc 키다.
   Kitty 프로토콜을 쓰는 터미널은 Esc 를 [CSI 27 u] 로 보내므로 이 길을 타지
   않는다. *)
let lone_escape_frames = 2

(* 답을 받기 전 칸 크기. 흔한 고정폭 글꼴의 비율이다. *)
let default_cols = 80
let default_rows = 24
let default_cell_w = 8
let default_cell_h = 16


type state = {
  mutable m : Dos_machine.t;  (** Shift+F11 이 저장한 기계로 바꾼다 *)
  out : Frame_out.t;
  state_file : Quicksave.t option;  (** [--state] — 없으면 F11 은 버리는 키다 *)
  fps : int;
  mutable cols : int;
  mutable rows : int;
  mutable area : (int * int) option;  (** 텍스트 영역 픽셀 크기 *)
  mutable tail : string;
  mutable tail_age : int;
  mutable buttons : int;
  mutable box : int * int;  (** 그림이 차지한 픽셀 *)
  mutable last : string;
  mutable last_digest : int;
  mutable redraw : bool;
  mutable quit : bool;
  mutable unmapped : int;
  mutable guest_cycles : int;  (** 돌린 CPU 사이클의 합 *)
  audio : Audio_pipe.t option;  (** [--audio-cmd] *)
  midi : Midi_synth.device option;  (** [--midi] *)
}

(* 기계를 바꾸면(Shift+F11) 새 기계도 소리를 낸다. 스냅숏은 표본을
   담지 않는다. MIDI 음원은 기계의 MIDI 설정에서 시작하므로, 되살린 기계의
   설정이 --midi 와 다른 장치의 것이면(또는 없으면) MIDI 는 울리지 않는다. *)
let midi_for st =
  match st.midi with
  | None -> None
  | Some device -> (
    match (Midi_synth.kind device, Dos_machine.midi_kind st.m) with
    | Some k, Some saved when Midi_settings.equal_kind k saved -> Some device
    | (None | Some _), (None | Some _) ->
      prerr_endline "the machine's MIDI settings are not of --midi's device: MIDI is silent";
      None)

let listen st =
  Option.iter
    (fun a -> Dos_machine.start_audio ~channels:(Audio_pipe.channels a) ?midi:(midi_for st) st.m ~rate:audio_rate)
    st.audio

let pump_audio st =
  match st.audio with
  | None -> ()
  | Some a -> Option.iter (Audio_pipe.push a) (Dos_machine.take_audio st.m)

let cell st =
  match st.area with
  | Some (w, h) -> (max 1 (w / max 1 st.cols), max 1 (h / max 1 st.rows))
  | None -> (default_cell_w, default_cell_h)

let apply st = function
  | Dosterm.Key w -> Dos_machine.push_key st.m w
  | Dosterm.Unmapped _ -> st.unmapped <- st.unmapped + 1
  | Dosterm.Quit -> st.quit <- true
  | Dosterm.Save_state -> (
    match st.state_file with
    | Some q -> Quicksave.save q st.m
    | None -> st.unmapped <- st.unmapped + 1)
  | Dosterm.Load_state -> (
    match st.state_file with
    | Some q ->
      (* 화면이 다르면 프레임 지문이 달라 다시 그린다. *)
      Option.iter (fun m -> st.m <- m; listen st) (Quicksave.load q)
    | None -> st.unmapped <- st.unmapped + 1)
  | Dosterm.Text_area { width; height } ->
    st.area <- Some (width, height);
    st.redraw <- true
  | Dosterm.Cells { cols; rows } ->
    st.cols <- cols;
    st.rows <- rows;
    st.redraw <- true
  | Dosterm.Graphics { id; reply } -> Frame_out.on_reply st.out ~id reply
  (* DA1 은 끝낼 때만 묻는다. 그 전에 온 답은 다른 프로그램이 물은 것이다. *)
  | Dosterm.Device_attributes -> ()
  | Dosterm.Mouse ev ->
    st.buttons <- Dosterm.buttons st.buttons ev;
    let fw, _ = Dos_machine.frame_dims st.m in
    let space = Dosterm.mouse_space ~mode:(Dos_machine.video_mode st.m) ~frame_width:fw in
    let x, y = Dosterm.to_guest ~box:st.box ~space (ev.x, ev.y) in
    Dos_machine.set_mouse st.m ~x ~y ~buttons:st.buttons

let poll_input st =
  let events, tail = Dosterm.parse (st.tail ^ Terminal.read_available ()) in
  List.iter (apply st) events;
  if tail <> "" && tail = st.tail then st.tail_age <- st.tail_age + 1 else st.tail_age <- 0;
  st.tail <- tail;
  if st.tail_age >= lone_escape_frames then begin
    List.iter (apply st) (Dosterm.lone_escape st.tail);
    st.tail <- "";
    st.tail_age <- 0
  end

(* 게스트를 [target] 사이클까지 돌린다. *)
let run_to st target =
  while st.guest_cycles < target && not (Dos_machine.exited st.m) do
    st.guest_cycles <- st.guest_cycles + Dos_machine.step st.m
  done

(* 프레임을 만드는 일([frame_rgb])은 비싸다. 터미널이 앞 그림을 다 받았고
   프레임 지문이 바뀌었을 때만 만든다. 앞의 것과 다를 때만 보낸다. *)
let draw st =
  Frame_out.tick st.out;
  let digest = Dos_machine.frame_digest st.m in
  if (not (Frame_out.busy st.out)) && (st.redraw || digest <> st.last_digest) then begin
    st.last_digest <- digest;
    let rgb = Dos_machine.frame_rgb st.m in
    if st.redraw || rgb <> st.last then begin
      let width, height = Dos_machine.frame_dims st.m in
      let cell_w, cell_h = cell st in
      let cols, rows = Dosterm.fit ~cols:st.cols ~rows:st.rows ~cell_w ~cell_h in
      Frame_out.post st.out { rgb; width; height; cols; rows };
      st.box <- (cols * cell_w, rows * cell_h);
      st.last <- rgb;
      st.redraw <- false
    end
  end

(* 돌린 시간(벽시계 초)을 돌려준다. [origin] 은 게스트 사이클 0 에 해당하는
   벽시계다. 버린 빚만큼 뒤로 민다. *)
(* 터미널 창을 닫으면 SIGHUP 이 온다. 기본 동작대로 바로 죽으면 터미널
   설정을 되돌리지 못하고 /tmp 의 임시 파일도 남는다. 신호는 표시만 하고
   루프가 보통처럼 끝나 [Terminal.with_terminal] 의 정리를 거치게 한다. *)
let stop_signal = ref None

let watch_signals () =
  List.iter
    (fun (signal, name) ->
      Sys.set_signal signal (Sys.Signal_handle (fun _ -> stop_signal := Some name)))
    [ (Sys.sighup, "SIGHUP"); (Sys.sigterm, "SIGTERM") ]

let play st =
  let frame = 1.0 /. float_of_int st.fps in
  let start = Unix.gettimeofday () in
  let origin = ref start in
  let next_draw = ref start in
  let cycles_at now = int_of_float ((now -. !origin) *. float_of_int (cpu_hz st.m)) in
  while not (st.quit || Option.is_some !stop_signal || Dos_machine.exited st.m) do
    poll_input st;
    let now = Unix.gettimeofday () in
    let behind = float_of_int (cycles_at now - st.guest_cycles) /. float_of_int (cpu_hz st.m) in
    if behind > max_lag then origin := !origin +. (behind -. max_lag);
    run_to st (cycles_at now);
    pump_audio st;
    let now = Unix.gettimeofday () in
    if now >= !next_draw then begin
      draw st;
      next_draw := Float.max (!next_draw +. frame) now
    end;
    Frame_out.pump st.out;
    (* 다음 그리기까지 잔다. 키가 오거나, 쓰던 그림을 터미널이 더 받을 수
       있게 되면 일찍 깬다. *)
    let now = Unix.gettimeofday () in
    if !next_draw > now then
      let writes = if Frame_out.writing st.out then [ Unix.stdout ] else [] in
      match Unix.select [ Unix.stdin ] writes [] (!next_draw -. now) with
      | _ -> ()
      | exception Unix.Unix_error (Unix.EINTR, _, _) -> ()
  done;
  Unix.gettimeofday () -. start

let mount_dir m dir =
  match Host_tree.files dir with
  | Error e ->
    prerr_endline ("cannot use " ^ e);
    exit 2
  | Ok files ->
    List.iter
      (fun (name, path) ->
        match Dos_machine.mount_file m name (Host_file.read path) with
        | Ok () -> ()
        | Error e -> prerr_endline ("skipped " ^ path ^ ": " ^ e))
      files

let () =
  let com = ref "" and exe = ref "" and dirs = ref [] and mounts = ref [] in
  let fps = ref default_fps and mouse = ref true and state = ref "" and save_dir = ref "" in
  let audio_cmd = ref "" and stereo = ref false and sound_blaster = ref true and cpu_mhz = ref None in
  let sb_model = ref Dos_sb.Sb2 and tandy_sound = ref false and lpt_dac = ref None and gus = ref false in
  let cpu = ref None and midi = ref None and midi_dir = ref "" in
  let specs =
    [ ("--com", Arg.Set_string com, "PATH  COM 이미지");
      ("--exe", Arg.Set_string exe, "PATH  MZ EXE 이미지");
      ("--dir", Arg.String (fun d -> dirs := d :: !dirs),
       "DIR  폴더의 파일을 하위 폴더까지 모두 대문자 이름으로 마운트한다");
      ("--mount", Arg.String (fun s -> mounts := s :: !mounts), "NAME=PATH  파일 하나를 마운트");
      ("--fps", Arg.Set_int fps, "N  초당 프레임(기본 30)");
      ("--no-mouse", Arg.Clear mouse, "  마우스 드라이버를 붙이지 않는다");
      ("--state", Arg.Set_string state,
       "FILE  F11 이 상태를 저장하고 Shift+F11 이 읽는 파일. --com·--exe 없이 주면 거기서 이어 한다");
      ("--save-dir", Arg.Set_string save_dir,
       "DIR  게임이 바꾼 파일을 끝날 때 여기에 쓴다. 시작할 때 여기 파일을 --dir 위에 싣는다");
      ("--cpu", Arg.String (fun s ->
         match Cpu_flag.parse s with
         | Ok model -> cpu := Some model
         | Error e ->
           prerr_endline e;
           exit 2),
       "286|386  CPU 모델(기본 286). 386 이면 32비트 레지스터·FS·GS·0Fh 명령이 돈다. --state 로 이어 할 때는 상태 파일의 기계를 쓴다");
      ("--cpu-mhz", Arg.Float (fun f -> cpu_mhz := Some f),
       "MHZ  CPU 속도(8086 사이클 기준, 기본 4.77). PIT 정수배로 맞춘다. --state 로 되살린 기계는 저장된 속도를 쓴다");
      ("--no-sound-blaster", Arg.Clear sound_blaster,
       "  Sound Blaster(220h, IRQ 7, DMA 1)를 빼고 연다. 기본은 SB 2.0 을 꽂는다. 게임 설정이 \
        Sound Blaster 인 게임은 카드가 없으면 DSP 를 기다리며 멈춘다. --state 로 이어 할 때는 \
        상태 파일의 기계를 쓴다");
      ("--sb-model",
       Arg.Symbol
         ( List.map fst Dos_sb.model_names,
           fun s -> Option.iter (fun m -> sb_model := m) (List.assoc_opt s Dos_sb.model_names) ),
       "  꽂는 Sound Blaster: 2 는 SB 2.0(기본), pro2 는 SB Pro 2(DSP 3.02, CT1345 믹서, \
        스테레오, OPL3), 16 은 SB16(DSP 4.05, 16비트 DMA 5, OPL3). --no-sound-blaster 면 \
        꽂지 않는다");
      ("--tandy-sound", Arg.Set tandy_sound,
       "  C0h·C1h 에 Tandy·PCjr 의 3음 칩(SN76496)을 꽂는다. SB16 과 함께 쓸 수 없다(RFC 0008). \
        --state 로 이어 할 때는 상태 파일의 기계를 쓴다");
      ("--lpt-dac",
       Arg.Symbol
         ( List.map fst Dos_lpt_dac.kind_names,
           fun s -> lpt_dac := List.assoc_opt s Dos_lpt_dac.kind_names ),
       "  LPT1(378h)에 DAC 를 꽂는다: covox 는 Covox Speech Thing, disney 는 Disney Sound \
        Source(RFC 0008). --state 로 이어 할 때는 상태 파일의 기계를 쓴다");
      ("--gus", Arg.Set gus,
       "  240h 에 Gravis UltraSound(IRQ 5, DMA 3)를 꽂고 ULTRASND 를 둔다. 음색 파일(*.PAT)은 \
        C:\\ULTRASND\\MIDI 에 직접 넣는다(RFC 0008). --state 로 이어 할 때는 상태 파일의 기계를 쓴다");
      ("--audio-cmd", Arg.Set_string audio_cmd,
       "CMD  소리(49716Hz 16비트 모노 raw)를 이 프로그램의 표준 입력으로 흘린다. \
        공백으로 나누고 셸을 거치지 않는다. 예: \"ffplay -nodisp -autoexit -f s16le \
        -ar 49716 -ch_layout mono -\"");
      ("--stereo", Arg.Set stereo,
       "  --audio-cmd 에 스테레오(왼쪽·오른쪽을 번갈아 둔 16비트 raw)를 흘린다(RFC 0008). \
        재생기에는 -ch_layout stereo 를 준다");
      ("--midi",
       Arg.Symbol (List.map fst Midi_data.kinds, fun s -> midi := List.assoc_opt s Midi_data.kinds),
       "  MIDI 음원을 고른다(RFC 0009). gm 은 --midi-dir 의 .sf2 하나로 General MIDI 를, \
        mt32 는 MT32_CONTROL.ROM·MT32_PCM.ROM(없으면 CM32L_CONTROL.ROM·CM32L_PCM.ROM)으로 \
        MT-32 를 낸다. 330h 에 MPU-401 을 꽂고, SB 의 MIDI 도 이 음원으로 간다. --audio-cmd 가 없으면 시작하지 않는다. \
        --state 로 이어 할 때는 상태 파일의 기계에 MPU-401 이 있어야 330h 가 들린다");
      ("--midi-dir", Arg.Set_string midi_dir, "DIR  --midi 의 음원 데이터가 든 폴더") ]
  in
  Arg.parse specs (fun a -> raise (Arg.Bad ("unexpected " ^ a)))
    "dosplay [--dir DIR] (--com PATH | --exe PATH | --state FILE) — Kitty 그래픽 터미널에서 실행, F12 로 끝";
  let speed =
    match !cpu_mhz with
    | None -> Dos_ports.pc_speed
    | Some mhz -> (
      match Dos_ports.speed_of_mhz mhz with
      | Ok speed -> speed
      | Error e ->
        prerr_endline ("bad --cpu-mhz: " ^ e);
        exit 2)
  in
  (* 요청한 음원을 낼 수 없으면 시작하기 전에 멈춘다(RFC 0009) *)
  let midi =
    (* the data is read only when it will be heard *)
    if Option.is_some !midi && !audio_cmd = "" then begin
      prerr_endline "--midi needs --audio-cmd: the module is heard only there";
      exit 2
    end;
    match Midi_data.of_flags ~known:Midi_mt32_known.roms !midi ~dir:!midi_dir with
    | Ok device -> device
    | Error e ->
      prerr_endline e;
      exit 2
  in
  if not (Unix.isatty Unix.stdin && Unix.isatty Unix.stdout) then begin
    prerr_endline "dosplay needs a terminal on stdin and stdout";
    exit 2
  end;
  let saves =
    if !save_dir = "" then None
    else
      match Save_dir.prepare !save_dir with
      | Ok () -> Some !save_dir
      | Error e ->
        prerr_endline ("cannot use --save-dir: " ^ e);
        exit 2
  in
  let originals = ref [] in
  let fresh () =
    let sound_blaster = if !sound_blaster then Some !sb_model else None in
    (match Dos_machine.check_sound_cards ~tandy_sound:!tandy_sound ~sound_blaster with
     | Ok () -> ()
     | Error e ->
       prerr_endline ("--tandy-sound: " ^ e);
       exit 2);
    let m =
      Dos_machine.create ?model:!cpu ~speed ~mpu401:(Option.is_some midi) ~tandy_sound:!tandy_sound ?lpt_dac:!lpt_dac
        ~gus:!gus ?midi:(Option.bind midi Midi_synth.kind) ?sound_blaster ()
    in
    List.iter (mount_dir m) (List.rev !dirs);
    List.iter
      (fun spec ->
        match String.index_opt spec '=' with
        | Some i ->
          (match
             Dos_machine.mount_file m (String.sub spec 0 i)
               (Host_file.read (String.sub spec (i + 1) (String.length spec - i - 1)))
           with
           | Ok () -> ()
           | Error e -> prerr_endline ("bad --mount " ^ e); exit 2)
        | None -> prerr_endline ("bad --mount (want NAME=PATH): " ^ spec))
      (List.rev !mounts);
    originals := Dos_machine.mounted_names m;
    Option.iter (mount_dir m) saves;
    if !com <> "" then Dos_machine.load_com m (Host_file.read !com)
    else Dos_machine.load_exe m (Host_file.read !exe);
    if !mouse then Dos_machine.attach_mouse m;
    m
  in
  let m =
    if !com <> "" || !exe <> "" then fresh ()
    else if !state <> "" then (
      match Quicksave.restore !state with
      | Ok m -> m
      | Error e ->
        prerr_endline ("cannot resume from " ^ !state ^ ": " ^ e);
        exit 2)
    else begin
      prerr_endline "need --com PATH, --exe PATH or --state FILE";
      exit 2
    end
  in
  let state_file = if !state = "" then None else Some (Quicksave.create !state) in
  let audio =
    if !audio_cmd = "" then None
    else
      let channels = if !stereo then Dos_audio.Stereo else Dos_audio.Mono in
      match Audio_pipe.start ~cmd:!audio_cmd ~channels ~max_queue_frames:audio_queue_frames with
      | Ok a -> Some a
      | Error e ->
        prerr_endline ("cannot start --audio-cmd: " ^ e);
        exit 2
  in
  let o = Frame_out.create () in
  let st =
    { m; out = o; state_file; fps = max 1 !fps; cols = default_cols; rows = default_rows; area = None;
      tail = ""; tail_age = 0; buttons = 0; box = (0, 0); last = ""; last_digest = 0;
      redraw = true; quit = false; unmapped = 0; guest_cycles = 0; audio; midi }
  in
  listen st;
  watch_signals ();
  (* 이어 할 때(--state 만)는 상태 파일이 기준이라 DIR 을 덮어 싣지 않는다.
     비교는 어느 쪽이든 시작한 기계와 한다. *)
  let saved = Option.map (fun dir -> Save_dir.create dir ~originals:!originals m) saves in
  (* 에뮬레이터가 예외로 멈춰도 게임이 쓴 파일은 남긴다. *)
  let write_back () =
    Option.iter
      (fun sd ->
        Save_dir.write_back sd st.m;
        Save_dir.report sd)
      saved
  in
  let wall =
    Fun.protect ~finally:write_back (fun () -> Terminal.with_terminal o (fun () -> play st))
  in
  (match !stop_signal with
   | Some name -> Printf.eprintf "stopped by %s\n" name
   | None ->
     if Dos_machine.exited st.m then
       Printf.eprintf "program exited with code %d\n" (Dos_machine.exit_code st.m)
     else prerr_endline "stopped with F12");
  (* 게스트 시간이 벽시계보다 많이 짧으면 이 호스트가 실시간을 못 따라갔다. *)
  Printf.eprintf "guest time %.2fs, wall time %.2fs, frames sent %d (%d via temp files)\n"
    (float_of_int st.guest_cycles /. float_of_int (cpu_hz st.m)) wall o.sent o.via_files;
  Option.iter (Printf.eprintf "temp-file frames not used: %s\n") o.gave_up;
  Option.iter Quicksave.report st.state_file;
  Option.iter
    (fun a ->
      Audio_pipe.close a;
      Audio_pipe.report a)
    st.audio;
  if st.unmapped > 0 then
    Printf.eprintf "%d key(s) had no BIOS word and were dropped\n" st.unmapped
