(** DOS 기계 — 8086/186 코어 + 1MB RAM + 장치 포트 + BIOS/DOS 인터럽트
    표면 + COM/MZ-EXE 로더.

    이 모듈은 바깥에 보이는 얼굴이다. 상태는 [Dos_state], 포트는
    [Dos_ports], BIOS 는 [Dos_bios], DOS 는 [Dos_dos] 가 맡는다.

    결정론: 같은 이미지에 같은 키를 같은 순서로 넣으면 같은 화면이
    나온다. 시각도 난수도 호스트에서 오지 않는다 — RTC 는 [set_clock] 이
    정한 기준시각에 CPU 사이클로 환산한 경과를 더해 만들고, 타이머 틱도
    사이클에서 나온다. DOS 의 시각은 BIOS 틱에서, 날짜는 부팅 때 RTC 에서
    정한 날 수에서 나온다([Dos_clock]).

    파일 계약: 하네스가 마운트한 것만 보인다. 게스트가 쓴 내용은 파일을
    닫을 때 마운트 표로 돌아가므로 같은 세션 안에서 저장하고 다시 열 수
    있다. 호스트 디스크에는 나가지 않는다. *)

type t = Dos_state.t

val check_sound_cards :
  tandy_sound:bool -> sound_blaster:Dos_sb.model option -> (unit, string) result
(** Whether {!create} takes these cards together: not the Tandy chip with
    an SB16. *)

val create :
  ?model:Cpu86.model -> ?speed:Dos_ports.speed -> ?mpu401:bool -> ?tandy_sound:bool ->
  ?lpt_dac:Dos_lpt_dac.kind -> ?gus:bool -> ?midi:Midi_settings.kind -> ?sound_blaster:Dos_sb.model ->
  unit -> t
(** [model] 은 기본이 [I80286] 이다. [I80386] 이면 게스트가 32 비트 레지스터,
    FS·GS, 0Fh 명령을 쓰고, CPU 판별이 386 을 본다. [speed] 를 주지 않으면
    IBM PC 의 4.77MHz 다.

    640KB 기계. [mpu401] 이면(기본 아님) 330h 에 UART 전용 MPU-401 을
    꽂는다([Dos_mpu401]). 카드를 찾은 게임이 intelligent 모드 명령을 쓰면,
    이 카드는 답하지 않으므로 그 게임은 답을 기다린다.

    [midi] 를 주면(기본 아님) MPU-401 과 DSP 가 보낸 MIDI 바이트가 그
    장치({!Midi_settings.kind})의 설정을 남긴다(RFC 0009 「스냅숏」). 채널의
    프로그램·볼륨·벤드, MT-32 의 메모리(SysEx 로 올린 음색 포함)다. 소리를
    켜든 끄든 같고 스냅숏의 끝 기록(태그 4)에 든다. 소리는 {!start_audio}
    에 준 음원이 내고, 그 음원은 이 설정에서 시작한다. [midi] 가 없으면
    MIDI 바이트는 아무것도 남기지 않고 소리도 내지 않는다.

    [sound_blaster] 를 주면(기본 아님) 220h·IRQ 7·DMA 1 에 그 Sound Blaster 를
    꽂는다([Dos_sb.Sb2] 는 SB 2.0, [Dos_sb.Sb_pro2] 는 FM 이 OPL3 인 SB Pro 2,
    [Dos_sb.Sb16] 은 16비트 DMA 5 와 두 번째 DMA 제어기를 가진 SB16).
    기본으로 꺼 둔다 — 카드를 찾은 게임이
    모델에 없는 전송을 고르면 IRQ 를 기다리다 멈추기 때문이다. 카드를 꽂은
    기계는 프로그램을 실을 때 루트 환경에 [BLASTER] 를 둔다
    ({!Dos_sb.blaster}, MPU-401 도 꽂았으면 [ P330] 을 붙인다).

    [tandy_sound] 면(기본 아님) C0h·C1h 에 Tandy·PCjr 의 3음 칩 SN76496 을
    꽂는다({!Dos_sn76496}, RFC 0008). 기계 정체성(F000:FFFE)은 그대로라
    정체성으로 Tandy 를 찾는 게임은 쓰지 않는다. 설치 프로그램에서 Tandy 소리를
    고르는 게임만 쓴다. SB16 과 함께 주면 [Invalid_argument] 다 — SB16 의
    두 번째 DMA 제어기도 C0h 를 쓴다({!check_sound_cards}).

    [lpt_dac] 를 주면(기본 아님) LPT1(378h-37Ah)에 Covox 나 Disney Sound
    Source 를 꽂고({!Dos_lpt_dac}, RFC 0008) BDA 0040:0008 에 378h 를 둔다.
    장비 워드는 원래 프린터 하나를 센다. 다른 카드와 함께 꽂을 수 있다.

    [gus] 면(기본 아님) 240h·340h 에 Gravis UltraSound 의 GF1 을 꽂는다
    ({!Dos_gus}, RFC 0008). IRQ 5, DMA 3, 표본 RAM 1MB 다. 프로그램을 실을 때
    루트 환경에 [ULTRASND=240,3,3,5,5] 와 [ULTRADIR=C:\ULTRASND] 를 둔다. 그
    폴더는 만들지 않는다: 음색 파일([*.PAT])은 운영자가 [C:\ULTRASND\MIDI] 에
    넣는다(DMX·ULTRAMID 가 [%ULTRADIR%\MIDI] 에서 찾는다). 다른 카드와 함께
    꽂을 수 있다. *)

(** {1 적재} *)

val load_com : ?name:string -> ?tail:string -> t -> string -> unit
(** COM 이미지를 PSP 세그먼트 0x1000 의 0x100 에 싣는다. CS=DS=ES=SS=PSP,
    IP=0x100, SP=0xFFFE, 스택 맨 위는 0 — RET 으로 돌아오면 PSP 의
    INT 20h 로 끝나는 실기 관례 그대로다. [name] 은 C: 루트 디렉터리의
    파일 이름이다. 주면 환경 블록 꼬리에 전체 경로를 쓴다
    ({!Dos_dos.load_com}). [tail] 은 명령 이름 바로 뒤 글자들로 PSP:80h 의
    명령줄 꼬리가 된다({!Dos_dos.load_com}). *)

val load_exe : ?name:string -> ?tail:string -> t -> string -> unit
(** MZ EXE 를 싣는다. 재배치 워드에 로드 세그먼트를 더하고 CS:IP/SS:SP
    를 헤더값 + 로드 세그먼트로 잡는다. DS/ES 는 PSP 세그먼트다.
    MZ 서명이 아니면 [Invalid_argument]. [name]·[tail] 은 [load_com] 과 같다. *)

val exe_payload_bytes : string -> (int, string) result
(** [load_exe] 가 이 이미지를 받는지, 싣기 전에 묻는다. 받으면 [Ok n] 이고
    [n] 은 메모리에 들어가는 바이트 수다({!Dos_dos.exe_payload_bytes}).
    아니면 [Error 글] 이고 글은 [load_exe] 가 [Invalid_argument] 로 내는 것과
    같다. 1MB 주소 공간을 넘는 [n] 은 [load_exe] 가 막지 않는다 — 20비트로
    돌아 낮은 주소(IVT)를 덮어쓴다. 막는 일은 부르는 쪽 몫이다. *)

val mount_file : t -> string -> string -> (unit, string) result
(** 게스트가 INT 21h 로 열 수 있는 파일. 이름은 루트에서 시작하는 DOS
    경로다 — [DATA\X.DAT] 나 [DATA/X.DAT] 처럼 쓰고, DOS 가 읽듯
    대문자로 바꾸고 8.3 으로 자른다({!Dos_path}). 위 디렉터리는 함께
    생긴다. DOS 이름이 될 수 없는 이름이나 디렉터리와 같은 이름은
    [Error] 다. *)

val read_mounted : t -> string -> string option
(** 마운트 표의 현재 내용 — 게스트가 저장한 결과를 하네스가 꺼낸다.
    이름은 [mount_file] 과 같이 읽는다. *)

val mounted_names : t -> string list

(** {1 실행} *)

type step_result =
  | Instruction of int
  | Waiting_for_input of int
  | Service_completed of int
  | Halted of int
  | Exited
(** Cycles used, distinguished from a completed guest instruction. *)

val step_result : t -> step_result

val step : t -> int
(** One guest instruction, or an idle quantum while a host input service
    waits. The caller's next instruction cannot run until that service
    completes. IRQ0 handlers still run and return to the suspended boundary.
    Returns the cycles used; after exit, returns 2 without advancing. *)

val run : t -> max_steps:int -> unit
(** 종료·HLT·[max_steps] 중 먼저 오는 것까지. HLT 에서 멈추므로
    타이머로 깨어나는 대기 루프를 계속 돌리려면 [run_until] 을 쓴다.
    [max_steps] includes input-service wait and completion quanta. *)

type stop_reason = Program_exited | Stop_requested | Budget_exhausted

type run_report = {
  machine_steps : int;
  instructions : int;
  elapsed_cycles : int;
  stop_reason : stop_reason;
}

val run_until : t -> max_steps:int -> stop:(t -> bool) -> run_report
(** Bounded execution with separate resource-budget consumption, completed
    guest instructions, and elapsed cycles. Every idle quantum consumes the
    machine-step budget, so an empty blocking read cannot run indefinitely.
    HLT is not a stop condition; timer interrupts may wake it. *)

type key_plan = { word : int; not_before : int }
(** [word] 는 (스캔 코드 lsl 8) lor ASCII. [not_before] 이전 스텝에는
    넣지 않는다. *)

val run_with_keys :
  ?on_step:(t -> int -> unit) ->
  ?on_key:(int -> int -> unit) ->
  t -> max_steps:int -> keys:key_plan list -> int
(** 키를 미리 다 밀어 넣지 않고, 게스트가 입력을 기다리다 굶는 순간
    하나씩 넣는다. 미리 넣으면 앞선 메뉴의 "아무 키나" 루프가 전부 먹어
    치운다. 어떤 상태가 된 다음에 넣어야 하는 키는 [not_before] 로
    묶는다. 대기 시간을 포함한 machine-step budget 소비량을 돌려준다.

    [on_step] 은 machine step마다, [on_key] 는 키를 넣을 때마다 불린다 — 추적
    출력을 붙이는 자리다. *)

val exited : t -> bool
val exit_code : t -> int

val halted : t -> bool
(** CPU 가 HLT 로 인터럽트를 기다린다. 종료와 다르다. *)

(** {1 입력} *)

val push_key : t -> int -> unit
(** 키 하나를 눌렀다 뗀다. 워드는 BIOS 가 INT 16h 로 돌려줄 (스캔 lsl 8)
    lor ASCII 다. 키보드 컨트롤러({!Dos_kbc})가 make·break 바이트를 포트
    0x60 에 차례로 올리고 바이트마다 IRQ1 을 낸다. BIOS INT 9 가 make
    바이트의 워드를 링에 넣고, INT 16h 와 INT 21h 입력이 그 링을 본다.
    INT 9 를 가로챈 게임은 포트 0x60 에서 스캔 코드를 직접 읽는다.

    IRQ1 은 IF 가 켜지고 IMR bit1 이 풀려 있어야 들어간다. 그 전까지 키는
    컨트롤러에 남아 있고 링에는 없다. *)

val hold_keys : t -> Dos_keymap.finger list -> unit
(** 지금부터 이 키들만 눌려 있다. 다음에 다시 부를 때까지 그대로다.
    앞서 눌려 있던 키 가운데 여기 없는 것은 지금 떼고, 계속 있는 키에는
    아무 바이트도 보내지 않는다. 그래서 같은 목록으로 몇 번을 불러도 키는
    한 번 눌린 채다. 빈 목록은 모두 뗀다.

    누름과 뗌을 직접 읽는 게임은 키가 눌린 시간을 보고, INT 16h 로 읽는
    게임은 오래 누른 키를 반복해서 받는다({!Dos_kbc.hold}). *)

val watches_keys : t -> bool
(** 프로그램이 INT 9 를 자기 처리기로 바꿔 놓았다 — 키가 눌리고 떼이는
    것을 스스로 읽는다. 아니면 BIOS 가 넣어 준 글자만 받는다. *)

val key_unread : t -> bool
(** 넣은 키 가운데 프로그램이 아직 안 가져간 것이 있다 — 링에 있거나,
    컨트롤러가 make 바이트를 아직 내주지 않았다. break 바이트만 남은 것은
    키가 아니다. *)

val named_keys : (string * int) list
(** 이름으로 부를 수 있는 키와 그 BIOS 워드. *)

val key_of_string : string -> (int, string) result
(** 키 이름 하나 또는 글자 하나를 BIOS 워드로. 이름은 [named_keys] 에
    있는 것들이고 대소문자를 가리지 않는다. US 자판에 자리가 없는 글자는
    거절한다 — 자리 없는 글자를 0 번 스캔 코드로 넣으면 게스트가 엉뚱한
    키로 읽는다. 줄바꿈(["\n"])은 [push_ascii] 와 같이 Enter 다. *)

val finger_of_string : string -> (Dos_keymap.finger, string) result
(** {!hold_keys} 에 넣을 키를 이름으로. [key_of_string] 이 받는 것에 더해
    [shift], [ctrl], [alt] 를 받는다. 이 셋은 글자를 만들지 않으므로
    {!push_key} 로 칠 수는 없고, 누르고 있을 수만 있다. *)

val key_to_string : int -> string
(** 워드를 이름으로. [key_of_string] 의 역이고, 이름 없는 워드는 글자
    하나이거나 16진수 네 자리다. 기록에 쓴다. *)

val push_ascii : t -> char -> unit
(** ASCII 한 글자 — US 자판 스캔 코드를 붙인다. 방향키처럼 글자가 아닌
    키는 [push_key] 로 워드를 직접 넣는다. *)

val type_string : t -> string -> unit

val input_requests : t -> int
(** 게스트가 키를 물었는데 링이 비어 있었던 횟수. 늘기만 한다.

    묻는 길은 둘이다. INT 16h(와 INT 21h 콘솔 입력)를 부르거나, BDA 링의
    머리 워드(0040:001A)를 직접 읽어 꼬리와 견준다. 키보드를 직접 읽는
    게임(삼국지3 의 카피프로텍션·이름 입력)은 뒤쪽만 쓴다. 머리를 읽은
    순간 링이 비어 있으면 똑같이 한 번 센다.

    [kbd_waiting] 은 래치라 "지금 기다리는가" 만 답한다 — 한 구간 안에서
    물었다가 받아간 것은 못 본다. 하네스가 "이 구간에서 입력을 요구했는가"
    를 알려면 앞뒤로 이 값을 재야 한다. *)

val kbd_waiting : t -> bool
(** The last keyboard read or poll found an empty ring. This observation
    includes nonblocking polls; it does not itself suspend guest execution. *)

val attach_mouse : t -> unit
(** INT 33h 에 마우스가 있다고 답하게 한다. 이미 기본으로 장착돼 있다 —
    KOEI 계열 게임은 부팅에서 AX=0 으로 드라이버를 검사하고, 없으면
    키보드 모드로 강제한다. *)

val set_mouse : t -> x:int -> y:int -> buttons:int -> unit
(** 하네스가 마우스 상태를 넣는다. [buttons] 비트 0 왼쪽, 1 오른쪽,
    2 가운데. 게스트가 INT 33h AX=0x0C 로 핸들러를 걸었고 이번 변화가 그
    마스크에 닿으면, 레지스터(AX 이벤트, BX 단추, CX·DX 좌표, SI·DI 그간
    이동량)를 채우고 핸들러를 far call 로 부른다 — 그 자리에서, 다음 run 을
    기다리지 않는다. 이동량은 호출이 소비하므로(AX=0x0B 와 같은 읽기) 호출
    뒤 AX=0x0B 는 0 을 돌려준다. 마스크가 0 이면 등록이 꺼진 것이다.
    게스트가 AX=07h·08h 로 범위를 정했으면 자리를 그 안으로 자르고,
    이동량도 자른 자리로 센다. 버튼마다 누름·뗌 횟수와 자리를 AX=05h·06h
    를 위해 남긴다. *)

(** {1 화면} *)

val frame_dims : t -> int * int
(** 텍스트 640x400, VGA 13h 320x200. *)

val screen_text : t -> string
(** 80x25 를 개행 포함 ASCII 로 — 사람이 눈으로 훑기 좋다. *)

val screen_text_utf8 : t -> string
(** 같은 화면을 코드 페이지 437 그대로 UTF-8 로 — 테두리와 기호가
    살아 있어 기계 판정에 쓴다. *)

val frame_rgb : t -> string
val frame_ppm : t -> string
val video_mode : t -> int
(** 지금 세워진 BIOS 비디오 모드 번호. *)

val screen_digest : t -> int
(** 지금 모드가 그리는 메모리의 지문. 두 번 같으면 화면이 그 사이에
    멈춰 있었다는 뜻이다 — 게스트가 반응을 끝냈는지 보는 값싼 신호.

    키를 물었다는 사실만으로는 모자란다: 게임 루프에 들어간 프로그램은
    키를 먹고 곧바로 다시 묻는다(ZZT 실측 631 명령). 그때 화면은 아직
    그리는 중이다. *)

val frame_digest : t -> int
(** [frame_rgb] 가 읽는 것 전부의 지문: 화면 메모리([screen_digest]), 모드,
    CGA 색 선택, 속성 팔레트, DAC. 두 번 같으면 [frame_rgb] 도 같다 — 지문이
    우연히 겹칠 때만 빼고. DAC 만 바꾸는 페이드는 [screen_digest] 에 잡히지
    않으니, 화면을 다시 그릴지 정할 때는 이것을 쓴다. *)

val pixel : t -> x:int -> y:int -> int
(** 화면에 보이는 그래픽 점 하나 — CGA 는 0-3, EGA/VGA 16색은 0-15,
    256색은 0-255. 256색은 CRTC 시작 주소를 따른다. 텍스트 모드에서는 늘
    0 이다. *)

(** {1 관측} *)

val cpu_of : t -> Cpu86.t

val cpu_hz : t -> int
(** 이 기계의 1초가 몇 사이클인지. [run_until] 을 시간으로 멈출 때 쓴다. *)

val psp_seg_of : t -> int

val mem_read : t -> int -> int
(** 물리 주소 한 바이트, RAM 에서. 16색·256색 모드의 0xA0000 창은 비디오
    어댑터의 평면이라 여기 없다 — 화면은 {!pixel} 로 읽는다. *)

val mem_write : t -> int -> int -> unit
(** 물리 주소 한 바이트 쓰기({!mem_read} 의 짝). 하네스가 게스트 RAM 에
    상태를 주입하는 용도. 값은 하위 8비트로 잘린다. *)

val on_unserved : t -> (Dos_state.unserved -> vector:int -> ax:int -> unit) -> unit
(** 이 기계가 받지 못한 INT 호출을 알려 줄 관찰자를 건다. 기계 동작은 그대로다.
    [No_function] 은 호스트 서비스(21h·10h·15h·16h·1Ah·33h)에 그 기능 갈래가 없을
    때, [Iret_stub] 은 프로그램이 부른 INT 가 ROM 의 IRET 스텁으로 갔을 때다.
    [ax] 는 호출 순간의 AX 다. *)

val on_int : t -> (vector:int -> ax:int -> bx:int -> cx:int -> dx:int -> unit) -> unit
(** 게스트가 부른 INT 의 진입마다 불릴 관찰자를 건다. 기계 동작은 그대로다.
    진입 시점의 범용 레지스터만 보이고 서비스의 반환값은 보이지 않는다 —
    반환 흐름은 다음 호출에서 게스트가 무엇을 하는가로 읽는다. 관찰자는
    기계 상태가 아니어서 스냅숏에 담기지 않는다. *)

val tick_count : t -> int
(** BIOS 타이머 틱(0x40:0x6C). 자정부터 센 수라 처음 값은 기준시각의
    틱이다(08:00:00 이면 524348). 18.2Hz 가 기본이고 게스트가 PIT
    분주비를 바꾸면 그만큼 빨라진다. 하루치(0x1800B0)에 닿으면 0 으로
    돌아간다. *)

val speaker_on : t -> bool
(** 스피커의 게이트와 데이터가 둘 다 열렸다. *)

val start_audio :
  ?channels:Dos_audio.channels -> ?midi:Midi_synth.device -> t -> rate:int -> unit
(** 지금부터 PC 스피커, Sound Blaster DAC, OPL2 소리를 초당 [rate] 개의
    프레임으로 만든다(RFC 0006). [channels] 를 주지 않으면 모노다.
    [Stereo] 면 프레임마다 왼쪽·오른쪽 표본 둘이다(RFC 0008). 표본은 기계가 간 길을 바꾸지 않는다.
    스냅숏은 표본도 OPL2 합성기의 위상·엔벨로프도 담지 않으므로 되살린 기계는
    다시 불러야 하고, 울리던 음은 다음 키온부터 다시 난다.

    MPU-401 과 DSP 가 보낸 MIDI 바이트는 [midi] 음원이 소리로 바꾼다
    (RFC 0009, {!Dos_ports.start_audio}). 주지 않으면 {!Midi_synth.Silent}
    라 소리가 없다. 음원은 기계의 MIDI 설정({!create} 의 [midi]) 사본에서
    울리는 음 없이 시작한다. 그래서 그 전에 게임이 올린 MT-32 음색과 고른
    프로그램이 그대로 들린다. 음원의 장치({!Midi_synth.kind})가 설정의
    장치와 다르거나 기계에 설정이 없으면 [Invalid_argument] 다
    ({!midi_kind} 로 먼저 묻는다). *)

val midi_kind : t -> Midi_settings.kind option
(** 기계가 MIDI 설정을 남기는 장치. {!create} 의 [midi], 되살린 기계는
    스냅숏의 것이다. *)

val take_audio : t -> Bytes.t option
(** 지금까지 만든 프레임 가운데 아직 가져가지 않은 것. 표본은 16비트
    부호 있는 리틀 엔디언이고, 스테레오면 왼쪽이 먼저다. {!start_audio} 를
    부르지 않았으면 [None] 이다. *)

val audio_clipped : t -> int option
(** 16비트 범위를 넘어 자른 표본 수. 믹서가 자른 것과 OPL2 가 채널을
    더하다 자른 것을 합한다. *)

val midi_dropped : t -> Midi_synth.dropped option
(** MIDI 음원이 내지 못한 것(RFC 0009): 끊기거나 너무 긴 SysEx, MT-32 가
    아무 데도 쓰지 않은 SysEx 데이터 바이트, MT-32 의 사건 줄이 차서 버린
    메시지. 소리를 켜지 않았으면 [None]. *)

val free_paras : t -> int
(** INT 21h AH=48h 이 지금 줄 수 있는 가장 큰 덩어리. *)

val set_clock :
  t -> year:int -> month:int -> day:int -> hour:int -> minute:int ->
  second:int -> unit
(** 게스트가 보는 기준시각. 기본은 1990-01-01 08:00:00. BIOS 틱
    (0x40:0x6C)과 DOS 날짜도 이 시각으로 다시 채운다 — 실기 BIOS 와 DOS 가
    부팅 때 RTC 를 읽어 하는 일이다. DOS 날짜는 1980-01-01..2099-12-31 만
    받는다. 그 밖이면 [Invalid_argument]. *)
