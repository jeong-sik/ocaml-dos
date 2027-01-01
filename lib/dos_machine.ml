(* DOS 기계 — 8086 + 1MB RAM + 장치 포트 + BIOS/DOS 인터럽트 표면 +
   COM/MZ-EXE 로더.

   구조: 상태는 Dos_state, 포트는 Dos_ports, BIOS 는 Dos_bios, DOS 는
   Dos_dos 가 맡는다. 이 파일은 그것들을 잇고 바깥에 내보이는 얼굴이다.

   결정론: 같은 이미지 + 같은 키 순서 = 같은 화면. 시각도 난수도
   호스트에서 오지 않는다. *)

type t = Dos_state.t

open Dos_state

let starve_threshold = 2000
let service_control_mask = Cpu86.f_interrupt lor Cpu86.f_trap

let accept_service t ~return_to = function
  | Completed -> finish_service_return t return_to
  | Control_transferred -> ()
  | Awaiting_input request ->
    let flags = Cpu86.flags t.cpu in
    set_input_continuations t @@ { request; service_return = return_to;
        return_control_flags = flags land service_control_mask;
        return_cs = Cpu86.seg t.cpu 1; return_ip = Cpu86.dump_ip t.cpu;
        return_ss = Cpu86.seg t.cpu 2; return_sp = Cpu86.reg16 t.cpu 4 }
      :: t.input_continuations;
    (* The host BIOS/DOS wait loop admits hardware IRQs. Keep the caller's
       control flags in its continuation, rather than leaking STI through
       the eventual service return. This also works beneath an old-vector
       guest hook, where the interrupt entry already cleared IF. *)
    Cpu86.set_flags t.cpu ((flags lor Cpu86.f_interrupt) land lnot Cpu86.f_trap)

(* [None]: IVT 가 0:0 인 벡터. 실기라면 0000:0000 으로 뛴다. *)
let host_service t ~return_to v =
  if v = Dos_bios.xms_control_id then begin
    (* The XMS control function is a far-called stub, not a vector:
       IVT[43h] stays the IRET stub. A move copies the way HIMEM's own
       MOVSW does: through the CPU's bus, so the planar video window
       takes it like guest stores. *)
    Dos_xms.control t.xms t.cpu ~read:(Cpu86.bus_read t.cpu)
      ~write:(Cpu86.bus_write t.cpu);
    Completed
  end
  else
  match Dos_bios.host_vector v with
  | Some Dos_divide_overflow -> Dos_dos.divide_overflow t; Control_transferred
  | Some Dos_terminate -> Dos_dos.terminate t; Control_transferred
  | Some Dos_call -> Dos_dos.service t ~return_to
  | Some Dos_keep -> Dos_dos.int27 t; Control_transferred
  | Some Ems -> Dos_ems.service t; Completed
  | Some Multiplex ->
    (match Dos_xms.multiplex t.cpu ~entry:(Dos_bios.rom_seg, Dos_bios.xms_entry_off) with
     | Dos_xms.Answered -> ()
     | Dos_xms.Not_xms -> report_unserved t No_function ~vector:v);
    Completed
  | Some (Bios s) -> Dos_bios.service t s
  | None -> Completed

(* 게스트 훅을 지나 서비스를 불렀을 때 호출자의 FLAGS 로 돌려줄 비트. *)
let service_status_mask t v =
  let ah = Cpu86.reg8 t.cpu 4 in
  match Dos_bios.host_vector v with
  | Some (Bios Keyboard) -> if ah = 0x01 || ah = 0x11 then Cpu86.f_zero else 0
  | Some (Bios (Time_of_day | System)) -> Cpu86.f_carry
  | Some Dos_call ->
    let fn = if ah = 0x0C then Cpu86.reg8 t.cpu 0 else ah in
    if fn = 0x06 then Cpu86.f_zero else Cpu86.f_carry
  | Some (Bios (Keyboard_irq | Rtc_irq | Video | Equipment | Memory_size | Mouse) | Dos_divide_overflow | Dos_terminate | Dos_keep | Multiplex | Ems)
  | None -> 0

(* A 386 machine has 16 MB and the A20 gate (RFC 0005 stage 2); the others
   keep their 1 MB. *)
let board_of_model = function
  | Cpu86.I80386 -> Dos_a20.Sixteen_megabytes
  | Cpu86.I8086 | Cpu86.I80186 | Cpu86.I80286 -> Dos_a20.One_megabyte

(* 0040:0008, the BIOS's word for LPT1's base port; 0 when there is none *)
let bda_lpt1 = 0x408

let check_sound_cards ~tandy_sound ~sound_blaster =
  match sound_blaster with
  | Some Dos_sb.Sb16 when tandy_sound ->
    Error "the Tandy chip and the SB16's second DMA controller both use port C0h"
  | Some (Dos_sb.Sb2 | Dos_sb.Sb_pro2 | Dos_sb.Sb16) | None -> Ok ()

let create ?(model = Cpu86.I80286) ?(speed = Dos_ports.pc_speed) ?(mpu401 = false)
    ?(tandy_sound = false) ?lpt_dac ?(gus = false) ?midi ?sound_blaster () =
  (match check_sound_cards ~tandy_sound ~sound_blaster with
   | Ok () -> ()
   | Error e -> invalid_arg ("Dos_machine.create: " ^ e));
  let board = board_of_model model in
  let a20 = Dos_a20.create board in
  let mem = Bytes.make (Dos_a20.memory_bytes board) '\000' in
  let video = Dos_video.create ~mem in
  (* CMOS 시계는 기계의 시각을 읽는다. 기계는 포트 뒤에 만들어지므로
     시계는 아래에서 잇는다. *)
  let wall_clock =
    ref (fun () -> invalid_arg "Dos_machine: CMOS clock read before the machine exists")
  in
  let cmos = Dos_cmos.create ~clock:(fun () -> !wall_clock ()) in
  let ports = Dos_ports.create ~speed ~mpu401 ~mem ~video ~sound_blaster ~cmos ~a20 in
  if tandy_sound then Dos_ports.plug_tandy_sound ports (Some (Dos_sn76496.create ()));
  Dos_ports.plug_lpt_dac ports (Option.map Dos_lpt_dac.create lpt_dac);
  if gus then Dos_ports.plug_gus ports (Some (Dos_gus.create ()));
  Dos_ports.plug_midi ports (Option.map Midi_settings.create midi);
  (* EGA/VGA 평면 모드에서는 0xA0000 이 평면 넷을 겹쳐 둔 창이다 —
     그래픽 컨트롤러를 지나야 하고, 읽기는 래치를 채우는 부수효과가
     있다. 나머지 주소는 그대로 배열이다. 주소는 먼저 보드의 마스크를 지난다:
     1MB 보드는 1MB 에서 감고, 16MB 보드는 24 비트만 쓰며 A20 이 닫히면
     20번 비트를 0 으로 둔다. *)
  (* A game that reads the keyboard itself polls the BIOS ring's head word
     at 0x41A against its tail instead of calling INT 16h (삼국지3's copy
     protection and name entry measured: no INT 16h after the logo). Reading
     the head is the guest looking at the keyboard, the same question INT
     16h asks, so it answers the same way: an empty ring is a starve, a
     pending key lowers the latch. The machine is built after this closure,
     so the answer is wired in below. *)
  let on_ring_poll = ref ignore in
  let read a =
    let a = a land a20.Dos_a20.mask in
    if a = bda_ring_head then !on_ring_poll ();
    if Dos_video.owns_address video a then Dos_video.mem_read video a
    else Char.code (Bytes.get mem a)
  in
  let write a v =
    let a = a land a20.Dos_a20.mask in
    if Dos_video.owns_address video a then Dos_video.mem_write video a v
    else Bytes.set mem a (Char.chr (v land 0xff))
  in
  let cpu =
    (* 기본은 286 이다. 1990년대 DOS 게임은 286 이상에서 돌았고 Borland
       컴파일러가 186 명령을 낸다. 기본을 바꾸면 게임의 CPU 판별 결과가 모두
       바뀌므로, 386 은 부르는 쪽이 고른다(RFC 0001 4 단계). *)
    Cpu86.create ~model ~read ~write
      ~port_in:(fun p -> Dos_ports.port_in ports p)
      ~port_out:(fun p v -> Dos_ports.port_out ports p v)
      ()
  in
  let t =
    {
      mem; cpu; ports;
      exited = false; exit_code = 0; video;
      host_files = Hashtbl.create 8; dirs = Hashtbl.create 8; cwd = Dos_path.root;
      handles = Hashtbl.of_seq (List.to_seq (standard_handles ()));
      open_files = Hashtbl.create 4;
      fcbs = Hashtbl.create 4;
      dta = 0x80; psp_seg = 0;
      kbd_wait = false; kbd_requests = 0;
      ext_scan_pending = 0; input_continuations = []; console_pending = "";
      free_base = 0x1000; free_top = 0x9FFF; blocks = []; find_queue = [];
      stubs = []; exec_frames = []; last_child_code = 0;
      epoch_year = 1990; epoch_month = 1; epoch_day = 1;
      epoch_hour = 8; epoch_min = 0; epoch_sec = 0;
      dos_days = 0;   (* 아래 Dos_dos.set_date_from_clock 가 기준시각으로 채운다 *)
      ems_pages = Dos_ems.boot_handles ();
      ems_mapped = Array.make Dos_ems.frame_pages None;
      ems_saved = Hashtbl.create 1;
      ems_names = Hashtbl.create 1;
      xms =
        (match board with
         | Dos_a20.Sixteen_megabytes -> Dos_xms.create ~memory:mem ()
         | Dos_a20.One_megabyte -> Dos_xms.create ());
      mouse = {
        (* 기본 부착 — 이 기계는 "마우스 드라이버가 상주한 PC"를 모델로 한다.
           KOEI 계열 게임은 부팅에서 INT 33h AX=0 으로 드라이버를 검사하고, 없으면
           키보드 모드로 강제한다(전투 배치 같은 마우스 UI 잠김). *)
        mouse_present = true; mouse_x = 0; mouse_y = 0;
        mouse_buttons = 0;
        mouse_cursor_flag = Dos_state.cursor_flag_after_reset;
        mouse_graphics_cursor = Dos_state.Default_arrow;
        mouse_text_cursor = Dos_state.default_text_cursor;
        mouse_dx = 0; mouse_dy = 0;
        mouse_motion = Dos_state.default_motion; mouse_carry_x = 0; mouse_carry_y = 0;
        mouse_handler_mask = 0; mouse_handler_seg = 0; mouse_handler_off = 0;
        mouse_presses = Dos_state.new_button_logs ();
        mouse_releases = Dos_state.new_button_logs ();
        (* 범위와 자리는 [Dos_bios.install] 이 BDA 를 채운 뒤 부팅 모드의
           가상 화면에 맞춰 다시 쓴다 *)
        mouse_range_x = (0, 0); mouse_range_y = (0, 0);
        mouse_drawn = Dos_state.Not_drawn;
      };
      on_unserved = (fun _ ~vector:_ ~ax:_ -> ());
      on_int = (fun ~vector:_ ~ax:_ ~bx:_ ~cx:_ ~dx:_ -> ())
    }
  in
  on_ring_poll :=
    (fun () -> if key_pending t then t.kbd_wait <- false else starve t);
  wall_clock :=
    (fun () ->
      let year, month, day, hour, minute, second = Dos_state.now_fields t in
      let weekday =
        match Dos_clock.date_of_fields ~year ~month ~day with
        | Some d -> Dos_clock.weekday (Dos_clock.days_of_date d)
        | None ->
          invalid_arg
            (Printf.sprintf "CMOS date %04d-%02d-%02d is outside 1980-01-01..2099-12-31"
               year month day)
      in
      { Dos_cmos.year; month; day; weekday; hour; minute; second });
  Dos_bios.install t;
  (* With a DAC on LPT1 the BIOS finds the port there; the equipment word
     already counts one printer (Dos_bios.equipment_word). *)
  if Option.is_some lpt_dac then Bytes.set_uint16_le t.mem bda_lpt1 Dos_lpt_dac.data_port;
  init_dos_data t;
  Dos_dos.set_date_from_clock t;
  Cpu86.set_int_hook cpu (fun vec ->
      let raw = vec land 0xff in
      t.on_int ~vector:raw ~ax:(Cpu86.reg16 cpu 0) ~bx:(Cpu86.reg16 cpu 3)
        ~cx:(Cpu86.reg16 cpu 1) ~dx:(Cpu86.reg16 cpu 2);
      match Dos_bios.private_service_vector t raw with
      | Some v ->
        (* A guest hook chaining to its saved old vector already chose this
           service. Looking up the real IVT again would reenter that hook. *)
        let status_mask = service_status_mask t v in
        let return_to = Interrupt_return {
          frame_ss = Cpu86.seg cpu 2; frame_sp = Cpu86.reg16 cpu 4; status_mask } in
        accept_service t ~return_to (host_service t ~return_to v)
      | None ->
        (* ROM 이 부르는 INT 1Ch 같은 것은 빼고, 프로그램이 부른 것만 *)
        if Dos_bios.ivt_is_iret_stub t raw && Cpu86.seg cpu 1 <> Dos_bios.rom_seg then
          report_unserved t Iret_stub ~vector:raw;
        if Dos_bios.ivt_is_own_stub t raw
           && Dos_bios.opens_irq_window ~vector:raw ~ah:(Cpu86.reg8 cpu 4)
        then deliver_to t ~sg:Dos_bios.rom_seg ~off:Dos_bios.irq_window_off
        else if (not (Dos_bios.ivt_is_own_stub t raw)) && deliver_ivt t raw then ()
        else accept_service t ~return_to:Direct_return
            (host_service t ~return_to:Direct_return raw));
  t

(* ---------- 로더 ----------

   몸통은 Dos_dos 에 있다 — EXEC(AH=4Bh) 자식을 같은 코드로 싣기
   때문이다. 여기선 루트 프로그램을 싣는 얼굴만 남긴다. *)

let load_com ?name ?tail t image =
  set_input_continuations t [];
  t.console_pending <- "";
  Dos_dos.load_com ?name ?tail t image

let load_exe ?name ?tail t image =
  Dos_dos.load_exe ?name ?tail t image;
  set_input_continuations t [];
  t.console_pending <- ""

let exe_payload_bytes = Dos_dos.exe_payload_bytes

(* ---------- 파일 마운트 ---------- *)

let path_error = function
  | Dos_path.Bad_drive -> "only drive C: exists"
  | Dos_path.Bad_name | Dos_path.Bad_last_name -> "not a DOS name"
  | Dos_path.Above_root -> ".. goes above the root"

(* Every directory above a mounted file exists, as it would on the disk the
   file was copied from. *)
let rec add_parents t p =
  match Dos_path.parent p with
  | None -> ()
  | Some dir ->
    if dir <> Dos_path.root then begin
      Hashtbl.replace t.dirs (Dos_path.key dir) ();
      add_parents t dir
    end

(* The mounted file that a directory above [p] would share its name with. *)
let rec file_above t p =
  match Dos_path.parent p with
  | None -> None
  | Some dir ->
    if dir = Dos_path.root then None
    else if Hashtbl.mem t.host_files (Dos_path.key dir) then Some dir
    else file_above t dir

let mount_file t name data =
  match Dos_path.parse ~cwd:Dos_path.root name with
  | Error e -> Error (Printf.sprintf "%S: %s" name (path_error e))
  | Ok p when p = Dos_path.root -> Error (Printf.sprintf "%S: the root is not a file" name)
  | Ok p when Hashtbl.mem t.dirs (Dos_path.key p) ->
    Error (Printf.sprintf "%S: a directory has that name" name)
  | Ok p when file_above t p <> None ->
    Error (Printf.sprintf "%S: a file has the name of a directory above it" name)
  | Ok p ->
    add_parents t p;
    Hashtbl.replace t.host_files (Dos_path.key p) (Bytes.of_string data);
    Ok ()

let read_mounted t name =
  match Dos_path.parse ~cwd:Dos_path.root name with
  | Error _ -> None
  | Ok p -> Option.map Bytes.to_string (Hashtbl.find_opt t.host_files (Dos_path.key p))

let mounted_names t =
  List.sort compare (Hashtbl.fold (fun k _ acc -> k :: acc) t.host_files [])

(* ---------- 실행 ---------- *)

type step_result =
  | Instruction of int
  | Waiting_for_input of int
  | Service_completed of int
  | Halted of int
  | Exited

let step_result t =
  if t.exited then Exited
  else begin
    Dos_ports.set_now t.ports (Cpu86.cycles t.cpu);
    let cyc = Cpu86.cycles t.cpu in
    let pic = Dos_ports.pic t.ports in
    (* 채널 0 의 OUT 이 오르면 IRQ0 을 요청한다. 그 사이 여러 번 올랐어도
       IRR 은 한 비트다. *)
    if Dos_ports.irq0_due t.ports then Dos_pic.raise_irq pic Dos_pic.Timer;
    if Dos_ports.rtc_irq_due t.ports then Dos_pic.raise_irq pic Dos_pic.Rtc;
    (* GUS 의 사건이 이 걸음에 왔는지는 DSP 를 돌리기 전에 본다. 소리를
       켰으면 DSP 가 걸음 안에서 카드를 먼저 당긴다(Dos_ports.start_audio).
       그 뒤에 보면 소리를 켠 기계만 카드를 걸음의 사이클까지 당기지 않는다. *)
    let gus_due = Dos_ports.gus_due t.ports in
    let kbc = Dos_ports.kbc t.ports in
    if cyc >= Dos_kbc.ready_at kbc && Dos_kbc.latch kbc ~hz:(Dos_ports.cpu_hz t.ports) ~now:cyc then
      Dos_pic.raise_irq pic Dos_pic.Keyboard;
    (* DSP 는 바이트·리셋·타이머 때가 오면 DMA 채널 1 에서 가져가고, 블록
       끝이면 IRQ 7 을 올린다. DMA 는 1MB 배열을 그대로 읽는다 — 비디오
       평면 창(A0000h)을 DMA 로 읽는 프로그램은 다루지 않는다. *)
    (match Dos_ports.sound_blaster t.ports with
     | Some sb when cyc >= Dos_sb.due_at sb ->
       if Dos_sb.advance sb ~hz:(Dos_ports.cpu_hz t.ports) ~now:cyc
            ~dma:(Dos_ports.dma t.ports) ~mem:t.mem then
         Dos_pic.raise_irq pic Dos_pic.Sound_blaster
     | Some _ | None -> ());
    (* GUS 의 타이머·DMA·음성 표시는 DSP 다음에 돈다. 소리를 켰으면 DSP 가
       소리를 바꾸기 전에 그때까지의 GUS 사건을 먼저 돌린다(Dos_ports). *)
    if cyc >= gus_due then Dos_ports.run_gus t.ports ~cycle:cyc;
    (* 요청은 IF 가 켜지고, 마스크가 풀리고, 같거나 높은 줄이 EOI 를 받을
       때까지 IRR 에 남는다 — 버리면 임계구역이 긴 프로그램에서 시계가
       느려지고 키가 사라진다. 벡터가 0:0 이면 아무것도 넣지 않고, 그 줄은
       핸들러가 생길 때까지 계속 묻는다. HLT 는 그 인터럽트로 깨어난다. *)
    (if Dos_pic.pending pic && interrupts_enabled t then
       match Dos_pic.next pic with
       | None -> ()
       | Some line ->
         if deliver_ivt t (Dos_pic.vector line) then begin
           Dos_pic.acknowledge pic line;
           Cpu86.wake t.cpu
         end);
    match t.input_continuations with
    | wait :: rest
      when Cpu86.seg t.cpu 1 = wait.return_cs && Cpu86.dump_ip t.cpu = wait.return_ip
           && Cpu86.seg t.cpu 2 = wait.return_ss && Cpu86.reg16 t.cpu 4 = wait.return_sp ->
      let result = match wait.request with
        | Bios_key -> Dos_bios.read_key t
        | Bios_wait -> Dos_bios.resume_wait t
        | Dos_input request -> Dos_dos.resume_input t request
      in
      (match result with
       | Completed ->
         set_input_continuations t rest;
         Cpu86.set_flags t.cpu
           ((Cpu86.flags t.cpu land lnot service_control_mask) lor wait.return_control_flags);
         finish_service_return t wait.service_return;
         (* Cpu86 normally delivers the single-step trap after an INT hook
            returns. A suspended hook deferred that boundary; do not execute
            the caller's next opcode before delivering its pending trap. *)
         if wait.return_control_flags land Cpu86.f_trap <> 0 then
           ignore (deliver_ivt t 1);
         Service_completed (Cpu86.idle t.cpu)
       | Control_transferred ->
         set_input_continuations t rest;
         Service_completed (Cpu86.idle t.cpu)
       | Awaiting_input request ->
         set_input_continuations t @@ { wait with request } :: rest;
         Waiting_for_input (Cpu86.idle t.cpu))
    | _ ->
      let was_halted = Cpu86.halted t.cpu in
      let cycles = Cpu86.step t.cpu in
      if was_halted then Halted cycles else Instruction cycles
  end

let step t =
  match step_result t with
  | Instruction cycles | Waiting_for_input cycles | Service_completed cycles
  | Halted cycles -> cycles
  | Exited -> 2

let exited t = t.exited
let exit_code t = t.exit_code
let halted t = Cpu86.halted t.cpu

let run t ~max_steps =
  let n = ref 0 in
  while (not t.exited) && (not (halted t)) && !n < max_steps do
    ignore (step t);
    incr n
  done

type stop_reason = Program_exited | Stop_requested | Budget_exhausted

type run_report = {
  machine_steps : int;
  instructions : int;
  elapsed_cycles : int;
  stop_reason : stop_reason;
}

let run_until t ~max_steps ~stop =
  let n = ref 0 and instructions = ref 0 and stopped = ref false in
  let start_cycles = Cpu86.cycles t.cpu in
  while (not t.exited) && (not !stopped) && !n < max_steps do
    (match step_result t with
     | Instruction _ -> incr instructions
     | Waiting_for_input _ | Service_completed _ | Halted _ | Exited -> ());
    incr n;
    if stop t then stopped := true
  done;
  { machine_steps = !n; instructions = !instructions;
    elapsed_cycles = Cpu86.cycles t.cpu - start_cycles;
    stop_reason = if t.exited then Program_exited
      else if !stopped then Stop_requested else Budget_exhausted }

(* ---------- 키 ---------- *)

let push_key t word =
  Dos_kbc.press (Dos_ports.kbc t.ports) ~hz:(Dos_ports.cpu_hz t.ports) ~now:(Cpu86.cycles t.cpu) word

let hold_keys t fingers =
  Dos_kbc.hold (Dos_ports.kbc t.ports) ~hz:(Dos_ports.cpu_hz t.ports) ~now:(Cpu86.cycles t.cpu)
    fingers

let watches_keys t = not (Dos_bios.ivt_is_own_stub t (Dos_pic.vector Dos_pic.Keyboard))

let key_unread t =
  key_pending t || Dos_kbc.holds_key (Dos_ports.kbc t.ports) ~now:(Cpu86.cycles t.cpu)

(* 굶주림을 보고 하나씩 넣는다. 키를 미리 다 밀어 넣으면 앞선 메뉴의
   "아무 키나" 루프가 전부 먹어 치운다 — 게임이 어떤 상태일 때 넣을지는
   [not_before] 스텝으로 묶는다(실측: ZZT 사전 메뉴). *)
type key_plan = { word : int; not_before : int }

let run_with_keys ?(on_step = fun _ _ -> ()) ?(on_key = fun _ _ -> ())
    t ~max_steps ~keys =
  let queue = Queue.create () in
  List.iter (fun k -> Queue.push k queue) keys;
  let n = ref 0 and starve = ref 0 in
  while (not t.exited) && !n < max_steps do
    on_step t !n;
    ignore (step t);
    incr n;
    if t.kbd_wait then begin
      incr starve;
      match Queue.peek_opt queue with
      | Some k when !starve >= starve_threshold && !n >= k.not_before ->
        ignore (Queue.pop queue);
        push_key t k.word;
        on_key k.word !n;
        starve := 0
      | _ -> ()
    end
    else starve := 0
  done;
  !n

(* ASCII 한 글자를 BIOS 링에 넣는다. 스캔 코드는 US 자판 기준이고,
   글자 키가 아닌 것(방향키 등)은 워드를 직접 넣어야 한다. *)
let scancode_of_ascii c =
  match c with
  | '\r' | '\n' -> 0x1C
  | '\027' -> 0x01
  | ' ' -> 0x39
  | '\b' -> 0x0E
  | '\t' -> 0x0F
  | 'a' .. 'z' | 'A' .. 'Z' ->
    let letters = "qwertyuiopasdfghjklzxcvbnm" in
    let codes =
      [| 0x10; 0x11; 0x12; 0x13; 0x14; 0x15; 0x16; 0x17; 0x18; 0x19;
         0x1E; 0x1F; 0x20; 0x21; 0x22; 0x23; 0x24; 0x25; 0x26;
         0x2C; 0x2D; 0x2E; 0x2F; 0x30; 0x31; 0x32 |]
    in
    (match String.index_opt letters (Char.lowercase_ascii c) with
     | Some i -> codes.(i)
     | None -> 0)
  | '1' .. '9' -> 0x02 + (Char.code c - Char.code '1')
  | '0' -> 0x0B
  (* 숫자 줄 오른쪽과 글자 줄 가장자리의 구두점. 윗글쇠로 치는 글자는 같은
     키의 자리다 — 대문자가 소문자 키의 자리인 것과 같다. 값은 AT 자판의
     make 코드다(Dos_keymap 의 표와 같다). *)
  | '!' -> 0x02 | '@' -> 0x03 | '#' -> 0x04 | '$' -> 0x05 | '%' -> 0x06
  | '^' -> 0x07 | '&' -> 0x08 | '*' -> 0x09 | '(' -> 0x0A | ')' -> 0x0B
  | '`' | '~' -> 0x29
  | '-' | '_' -> 0x0C
  | '=' | '+' -> 0x0D
  | '[' | '{' -> 0x1A
  | ']' | '}' -> 0x1B
  | ';' | ':' -> 0x27
  | '\'' | '"' -> 0x28
  | '\\' | '|' -> 0x2B
  | ',' | '<' -> 0x33
  | '.' | '>' -> 0x34
  | '/' | '?' -> 0x35
  | _ -> 0

(* 글자 하나의 BIOS 워드. 글에서 줄을 바꾸는 '\n' 은 Enter 다. 제 글자 코드
   0Ah 를 그대로 넣으면 1C0Ah, 곧 자판의 Ctrl+Enter 가 된다. *)
let word_of_ascii c =
  let ascii = match c with '\n' -> '\r' | c -> c in
  (scancode_of_ascii c lsl 8) lor Char.code ascii

(* 이름이 있는 키 — BIOS 가 INT 16h 로 돌려주는 워드(스캔 코드 lsl 8 lor
   ASCII) 그대로다. 글자가 아닌 키는 ASCII 자리가 0 이고, 그래서 게스트가
   "확장 키" 로 알아본다. 표에 없는 키는 이름으로 부를 수 없다 — 워드를
   직접 넣는 길([push_key])은 그대로 열려 있다. *)
let named_keys =
  [ ("up", 0x4800); ("down", 0x5000); ("left", 0x4B00); ("right", 0x4D00);
    ("home", 0x4700); ("end", 0x4F00); ("pgup", 0x4900); ("pgdn", 0x5100);
    ("insert", 0x5200); ("delete", 0x5300);
    ("enter", 0x1C0D); ("return", 0x1C0D); ("esc", 0x011B);
    ("space", 0x3920); ("tab", 0x0F09); ("backtab", 0x0F00);
    ("backspace", 0x0E08);
    ("f1", 0x3B00); ("f2", 0x3C00); ("f3", 0x3D00); ("f4", 0x3E00);
    ("f5", 0x3F00); ("f6", 0x4000); ("f7", 0x4100); ("f8", 0x4200);
    ("f9", 0x4300); ("f10", 0x4400) ]

let key_of_string name =
  let lower = String.lowercase_ascii (String.trim name) in
  match List.assoc_opt lower named_keys with
  | Some w -> Ok w
  | None ->
    if String.length name = 1 then begin
      let c = name.[0] in
      (* 스캔 코드가 0 이면 US 자판에 그 글자의 자리가 없다. 자리 없는
         글자를 0 번 스캔 코드로 넣으면 게스트가 엉뚱한 키로 읽는다. *)
      if scancode_of_ascii c = 0 then Error (Printf.sprintf "no key for character %C" c)
      else Ok (word_of_ascii c)
    end
    else
      Error
        (Printf.sprintf "unknown key %S — name one of [%s] or one character"
           name
           (String.concat " " (List.map fst named_keys)))

let named_modifiers =
  [ ("shift", Dos_keymap.Shift); ("ctrl", Dos_keymap.Ctrl); ("alt", Dos_keymap.Alt) ]

let finger_of_string name =
  match List.assoc_opt (String.lowercase_ascii (String.trim name)) named_modifiers with
  | Some m -> Ok (Dos_keymap.Modifier m)
  | None -> Result.map (fun word -> Dos_keymap.Key word) (key_of_string name)

let key_to_string word =
  match List.find_opt (fun (_, w) -> w = word) named_keys with
  | Some (n, _) -> n
  | None ->
    let a = word land 0xff in
    if a >= 0x20 && a < 0x7f then String.make 1 (Char.chr a)
    else Printf.sprintf "%04x" word

let push_ascii t c = push_key t (word_of_ascii c)

let type_string t s = String.iter (fun c -> push_ascii t c) s

let kbd_waiting t = t.kbd_wait
let input_requests t = t.kbd_requests

(* ---------- 화면 ---------- *)

let frame_dims t = Dos_video.dims t.video
let screen_text t = Dos_render.text_ascii t.mem ~cols:(cols t) ~cell:(Dos_video.text_cell t.video)
let screen_text_utf8 t =
  Dos_render.text_utf8 t.mem ~cols:(cols t) ~cell:(Dos_video.text_cell t.video)

let frame_rgb t =
  let pal = Dos_ports.palette t.ports in
  if Dos_video.screen_blanked t.video then begin
    let width, height = Dos_video.dims t.video in
    Dos_render.rgb_solid ~width ~height pal
  end
  else
  match Dos_video.kind t.video with
  | Dos_video.Text ->
    Dos_render.rgb_text t.mem ~cols:(cols t) ~cell:(Dos_video.text_cell t.video)
      ~attr:(Dos_video.attr_palette t.video) ~pal
      ~blink:(Dos_video.text_blink t.video)
  | Dos_video.Cga4 ->
    Dos_render.rgb_cga4 t.mem ~mode:(Dos_video.mode t.video)
      ~color_select:(Dos_video.cga_color_select t.video)
  | Dos_video.Cga2 -> Dos_render.rgb_cga2 t.mem
  | Dos_video.Planar -> Dos_render.rgb_indexed (Dos_video.screen16 t.video) pal
  | Dos_video.Linear256 -> Dos_render.rgb_indexed (Dos_video.screen256 t.video) pal

let frame_ppm t =
  let w, h = frame_dims t in
  Printf.sprintf "P6\n%d %d\n255\n%s" w h (frame_rgb t)

(* ---------- 관측·주입 ---------- *)

let cpu_of t = t.cpu
let cpu_hz t = Dos_ports.cpu_hz t.ports
let psp_seg_of t = t.psp_seg
let mem_read t a = rd8 t a
let mem_write t a v = wr8 t a v
let tick_count t = read_ticks t

let on_unserved t f = t.on_unserved <- f

let on_int t f = t.on_int <- f
let speaker_on t = Dos_ports.speaker_on t.ports

(* 소리는 지금 CPU 사이클까지 만든다. 포트 쪽 시각([Dos_ports.set_now])은
   스텝만 맞춘다 — 그 값은 스냅숏에 들어가므로, 소리를 켜고 표본을 가져가도
   스냅숏이 같다. *)
let start_audio ?channels ?midi t ~rate =
  Dos_ports.start_audio ?channels ?midi t.ports ~rate ~cycle:(Cpu86.cycles t.cpu)
let take_audio t = Dos_ports.take_audio t.ports ~cycle:(Cpu86.cycles t.cpu)
let midi_kind t = Option.map Midi_settings.kind (Dos_ports.midi_settings t.ports)

let audio_clipped t = Dos_ports.audio_clipped t.ports
let midi_dropped t = Dos_ports.midi_dropped t.ports
let video_mode t = Dos_video.mode t.video
let screen_digest t = Dos_video.screen_digest t.video

(* [frame_rgb] 가 읽는 입력을 하나씩 섞는다. [frame_rgb] 가 새 입력을
   읽게 되면 여기에도 넣는다. *)
let frame_digest t =
  let mix h v = Hashtbl.hash (h, v) in
  let h = mix (Dos_video.screen_digest t.video) (Dos_video.mode t.video) in
  let h = mix h (Dos_video.cga_color_select t.video) in
  let h = Array.fold_left mix h (Dos_video.attr_palette t.video) in
  Array.fold_left (fun h (r, g, b) -> mix (mix (mix h r) g) b) h (Dos_ports.palette t.ports)
let pixel t ~x ~y = Dos_video.screen_pixel t.video ~x ~y

let set_clock t ~year ~month ~day ~hour ~minute ~second =
  t.epoch_year <- year;
  t.epoch_month <- month;
  t.epoch_day <- day;
  t.epoch_hour <- hour;
  t.epoch_min <- minute;
  t.epoch_sec <- second;
  Dos_bios.set_ticks_from_clock t;
  Dos_dos.set_date_from_clock t

let attach_mouse t = t.mouse.mouse_present <- true

let set_mouse t ~x ~y ~buttons =
  let m = t.mouse in
  (* 하네스는 놓을 자리를 준다. AX=07h·08h 범위 밖이면 범위 끝에 놓고,
     이동량과 이동 이벤트도 그 자리로 센다 — 범위 밖 자리를 거듭 줘도
     움직이지 않은 마우스가 이벤트를 내지 않는다. *)
  let x = Dos_state.clamp_to m.mouse_range_x x
  and y = Dos_state.clamp_to m.mouse_range_y y in
  let moved = x <> m.mouse_x || y <> m.mouse_y in
  let motion = m.mouse_motion in
  let mdx, carry_x =
    Dos_state.mickeys_of_pixels ~per_8:motion.mickeys_x ~carry:m.mouse_carry_x (x - m.mouse_x)
  and mdy, carry_y =
    Dos_state.mickeys_of_pixels ~per_8:motion.mickeys_y ~carry:m.mouse_carry_y (y - m.mouse_y)
  in
  m.mouse_dx <- m.mouse_dx + mdx;
  m.mouse_dy <- m.mouse_dy + mdy;
  m.mouse_carry_x <- carry_x;
  m.mouse_carry_y <- carry_y;
  m.mouse_x <- x;
  m.mouse_y <- y;
  (* 게임에 알리는 좌표는 칸 단위다 — 버튼 기록과 핸들러 인자도 03h 와 같다
     (CuteMouse 는 칸으로 내린 자리 granpos 를 기록하고 건넨다) *)
  let space = Dos_mouse_space.current t.mem in
  let cell_x = Dos_mouse_space.cell_x space x and cell_y = Dos_mouse_space.cell_y space y in
  let old_buttons = m.mouse_buttons in
  m.mouse_buttons <- buttons;
  for i = 0 to Dos_state.mouse_button_count - 1 do
    let bit = 1 lsl i in
    let log =
      match old_buttons land bit <> 0, buttons land bit <> 0 with
      | false, true -> Some m.mouse_presses.(i)
      | true, false -> Some m.mouse_releases.(i)
      | false, false | true, true -> None
    in
    Option.iter
      (fun (l : Dos_state.button_log) ->
        l.times <- l.times + 1;
        l.last_x <- cell_x;
        l.last_y <- cell_y)
      log
  done;
  (* AX=0x0C 등록에 닿은 이벤트를 핸들러에 far call 로 건넨다. 비트 번호는
     실기 마우스 드라이버와 같다(Ralf Brown rb-5968): 0x01 이동,
     0x02/0x04 왼쪽 누름/뗌, 0x08/0x10 오른쪽 누름/뗌, 0x20/0x40 가운데
     누름/뗌. 마스크가 0 이면 등록이 꺼진 것으로 보고 부르지 않는다. *)
  let edge bit press release =
    let was = old_buttons land bit <> 0 and now = buttons land bit <> 0 in
    if (not was) && now then press else if was && (not now) then release else 0
  in
  let events =
    (if moved then 0x01 else 0)
    lor edge 0x1 0x02 0x04 lor edge 0x2 0x08 0x10 lor edge 0x4 0x20 0x40
  in
  (* 드라이버는 사건마다 커서를 다시 그린 뒤 핸들러를 부른다(DOSBox-X
     INT74_Handler 의 DrawCursor). 숨어 있으면 그리지 않는다. *)
  if events <> 0 then Dos_mouse_cursor.draw t;
  let mask = m.mouse_handler_mask in
  if mask <> 0 && events land mask <> 0
     && (m.mouse_handler_seg <> 0 || m.mouse_handler_off <> 0)
  then begin
    let cpu = t.cpu in
    Cpu86.set_reg16 cpu 0 events;
    Cpu86.set_reg16 cpu 3 m.mouse_buttons;
    Cpu86.set_reg16 cpu 1 cell_x;
    Cpu86.set_reg16 cpu 2 cell_y;
    Cpu86.set_reg16 cpu 6 m.mouse_dx;
    Cpu86.set_reg16 cpu 7 m.mouse_dy;
    (* 이동량은 호출이 소비한다 — AX=0x0B 와 같은 읽기다. *)
    m.mouse_dx <- 0;
    m.mouse_dy <- 0;
    Dos_state.deliver_call t m.mouse_handler_seg m.mouse_handler_off
  end

let free_paras t = Dos_dos.largest_free t
