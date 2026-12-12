(** 게스트가 보는 하드웨어 포트 — PIT 타이머, PIC({!Dos_pic}), DMA({!Dos_dma}), 키보드
    컨트롤러({!Dos_kbc}), VGA DAC, CRTC, PC 스피커, CGA 상태 레지스터, CMOS 시계({!Dos_cmos}).

    이 포트들이 무엇을 돌려주는지가 게임의 진행 조건이 된다. 고정값을
    돌려주면 상태 변화를 기다리는 루프가 영원히 안 풀린다 — CGA 재주사
    비트와 스피커 리프레시 비트가 그렇다(ZZT 실측).

    시간에 의존하는 포트(PIT 카운터, 재주사 비트)는 벽시계가 아니라
    CPU 누적 사이클로 답한다. 같은 이미지 + 같은 입력 = 같은 실행이라는
    결정론 계약을 포트도 지킨다. *)

type t

(** {1 CPU 속도}

    속도는 PIT 한 틱(1/1193182초)에 CPU 사이클이 몇 개 도는가다. 게스트가
    시간을 재는 길 — IRQ0 간격, PIT 카운터, 리프레시 비트, 재주사 비트,
    OPL 타이머, 시각 — 은 이 값으로 사이클을 실제 시간에 맞춘다. 사이클은
    8086 명령표의 값이라서 속도는 "8086 으로 치면 몇 MHz" 다. *)

type speed

val pit_hz : int
(** PIT 입력 클록(1.193182MHz). 한 펄스가 PIT 한 틱이다. *)

val game_port_released : int
(** 포트 201h 가 주는 값: 버튼 넷이 떼어지고(비트 4-7 = 1) 축 넷이
    방전된(비트 0-3 = 0) 조이스틱 없는 상태. *)

val pc_speed : speed
(** IBM PC 의 4.77MHz(PIT 한 틱에 4 사이클). *)

val speed_of_mhz : float -> (speed, string) result
(** 가장 가까운 PIT 정수배로 맞춘다. 12 는 PIT 10 배인 11.93MHz 가 된다.
    1.19MHz(1 배)보다 느리거나 1193MHz(1000 배)보다 빠르면, 또는 NaN 이나
    무한대면 [Error]. *)

val speed_hz : speed -> int
(** 그 속도의 CPU 클록(Hz). *)

val cga_palette : (int * int * int) array
(** CGA 16색 — 속성 바이트의 하위 니블이 글자색, 상위 니블이 바탕색. *)

val create :
  speed:speed -> mpu401:bool -> mem:Bytes.t -> video:Dos_video.t ->
  sound_blaster:Dos_sb.model option ->
  cmos:Dos_cmos.t -> a20:Dos_a20.t -> t
(** [a20] 는 8042(D1h·DDh·DFh)와 포트 92h 가 함께 움직이는 A20 게이트다. 16MB
    보드만 포트 92h 를 받는다(bit 1 이 A20 선, bit 0 의 빠른 리셋은 하지 않는다).
    1MB 보드는 포트 92h 를 받지 않아 읽으면 FFh 다.
    [speed] 는 CPU 속도다. [mpu401] 이면 330h·331h 를 MPU-401 에 넘긴다(MIDI
    바이트는 버린다). Tandy·PCjr 의 3음 칩은 없이 시작한다
    ({!plug_tandy_sound}). 포트 70h·71h 는 [cmos] 로 넘긴다. [mem] 은 1MB 게스트 메모리 — CRTC 커서 레지스터를 BDA(0x450/0x451)
    와 같은 값으로 유지하는 데 쓴다. 커서의 진실 원천은 하나여야 한다.
    비디오 어댑터의 포트(시퀀서·그래픽 컨트롤러·속성·CRTC)는 [video] 로
    넘긴다. CRTC 커서 레지스터(0x0A/0x0B/0x0E/0x0F)를 쓰면 어댑터가 받은
    뒤 BDA 를 맞춘다. [sound_blaster] 가 [Some model] 이면 220h 에 그 Sound
    Blaster({!Dos_sb})를 꽂는다 — DSP 포트를 받고, 228h·229h 를 388h·389h 로
    보낸다. SB Pro 2 와 SB16 이면 FM 칩이 OPL3 다. 220h-223h 를 388h-38Bh
    로 보내고, 38Ah·38Bh 가 둘째 뱅크를 쓴다. SB16 이면 그 카드의 두 번째
    DMA 제어기({!Dos_sb.dma16})가 짝수 포트 C0h-DEh 와 페이지 89h·8Ah·8Bh·8Fh
    를 받는다. 다른 기계에서는 그 포트를 아무도 받지 않는다. 스냅숏은 모델을 바이트 하나로
    담는다(0 없음, 1 SB 2.0, 2 SB Pro 2, 3 SB16). OPL3 는 첫 뱅크 뒤에 둘째
    뱅크와 주소 래치의 뱅크 비트를 담는다. *)

val bda_page_size : int
val bda_page_start : int
val bda_cursor_pos : int
val bda_active_page : int
val page_count : int
(** BIOS 데이터 영역에서 쪽 크기(0x44C), 보이는 쪽의 시작 오프셋(0x44E),
    쪽 여덟 장의 커서(0x450 + 2 × 쪽: 열, 행), 보이는 쪽 번호(0x462).
    게스트가 CRTC 커서 레지스터를 쓰면 이 모듈이 보이는 쪽의 커서 칸을
    맞춘다. BIOS 도 같은 자리를 쓴다. *)

val set_now : t -> int -> unit
(** 현재 CPU 누적 사이클. 기계가 매 스텝 알려준다. *)

val cpu_hz : t -> int
(** 이 기계의 CPU 클록(Hz). 사이클을 초로 바꿀 때 쓴다. *)

val port_in : t -> int -> int
val port_out : t -> int -> int -> unit

val irq0_due : t -> bool
(** 지난 물음 뒤로 PIT 채널 0 의 OUT 이 낮음에서 높음으로 바뀌었다 — IRQ0
    요청이다. 참이면 [set_now] 의 시각 뒤로 다음 상승을 잡는다. 그 사이 여러
    번 올랐어도 한 번이다(8259 IRR 은 한 비트다). 기계가 매 스텝 [set_now]
    뒤에 부른다.

    채널 0 은 BIOS POST 뒤의 상태(모드 3, 카운트 65536 = 18.2Hz)로 켜진다.
    게임이 음악·부드러운 이동을 위해 모드와 카운트를 바꾼다. 상승 간격과
    시점은 {!Dos_pit} 가 그 카운트를 실은 때부터 센다. *)

val rtc_irq_due : t -> bool
(** RTC 의 IRQF 가 [set_now] 의 시각까지 0 에서 1 로 바뀌었다 — IRQ8
    요청이다. 레지스터 C 를 읽기 전에는 다시 참이 되지 않는다. 기계가 매
    스텝 [set_now] 뒤에 부른다. *)

val pic : t -> Dos_pic.t
(** 포트 0x20·0x21 의 인터럽트 컨트롤러. 기계가 IRQ 를 올리고 고른다. *)

val dma : t -> Dos_dma.byte Dos_dma.t
(** 포트 00h-0Fh 와 81h·82h·83h·87h 의 DMA 컨트롤러. 장치가 바이트를 당겨 간다. *)

val sound_blaster : t -> Dos_sb.t option
(** 꽂힌 Sound Blaster. 기계가 때가 되면 {!Dos_sb.advance} 를 부르고 IRQ 7 을
    올린다. 22Eh·22Fh 읽기·리셋·새 전송으로 DSP 가 선을 내리면, CPU 가 아직
    안 받은 PIC 요청은 이 모듈이 거둔다. *)

val has_mpu401 : t -> bool
(** 330h 에 MPU-401 이 꽂혀 있는지. [BLASTER] 변수의 [P330] 을 정한다. *)

val tandy_sound : t -> Dos_sn76496.t option
(** C0h·C1h 의 3음 칩. 기계 상태라 스냅숏의 끝 기록(태그 1)에 든다. *)

val plug_tandy_sound : t -> Dos_sn76496.t option -> unit
(** 칩을 꽂거나 뺀다. 꽂으면 C0h·C1h 쓰기를 칩({!Dos_sn76496})에 넘긴다.
    읽기는 받지 않는다. SB16 과 함께 꽂는 것은 부르는 쪽이 막는다(둘 다
    C0h 를 쓴다). 기계를 만들 때와 스냅숏을 되살릴 때 부른다. 소리를 켠
    뒤에 부르면 [Invalid_argument] 다(듣는 쪽 사본이 옛 칩에 남는다). *)

val lpt_dac : t -> Dos_lpt_dac.t option
(** LPT1(378h-37Ah)의 DAC. 기계 상태라 스냅숏의 끝 기록(태그 2)에 든다. *)

val plug_lpt_dac : t -> Dos_lpt_dac.t option -> unit
(** DAC 를 꽂거나 뺀다. 꽂으면 378h·37Ah 쓰기와 378h-37Ah 읽기를 DAC
    ({!Dos_lpt_dac})에 넘긴다. 379h 쓰기는 받지 않는다. 기계를 만들 때와
    스냅숏을 되살릴 때 부른다. 소리를 켠 뒤에 부르면 [Invalid_argument]
    다. *)

val gus : t -> Dos_gus.t option
(** 240h 의 Gravis UltraSound({!Dos_gus}). 기계 상태라 스냅숏의 끝 기록
    (태그 3)에 든다. *)

val plug_gus : t -> Dos_gus.t option -> unit

(** 카드를 꽂거나 뺀다. 꽂으면 240h-24Fh 와 340h-347h 의 접근을 카드에
    넘긴다. 카드가 받지 않는 포트는 아무도 받지 않는다. 카드의 IRQ 선은
    IRQ 5 다({!Dos_pic.Gus}): 선이 오르면 PIC 에 묻고, 내리면 CPU 가 아직 안
    받은 요청을 거둔다. 소리를 켠 뒤에 부르면 [Invalid_argument] 다. *)

val gus_due : t -> int
(** 카드의 다음 사건(타이머 만료, DMA 슬롯, 음성 표시가 서는 프레임)의
    CPU 사이클. 카드가 없으면 [max_int]. *)

val midi_settings : t -> Midi_settings.t option
(** What the MIDI bytes of 330h and the DSP left behind (RFC 0009
    「스냅숏」). Machine state, kept with sound on or off: it goes in the
    snapshot's end record (tag 4). *)

val plug_midi : t -> Midi_settings.t option -> unit
(** Gives the machine MIDI settings, or takes them away. From here on
    every MIDI byte of the MPU-401 and of the DSP (UART mode and 38h,
    {!Dos_sb.on_midi}) reaches them, sound on or off. Called when the
    machine is made and when a snapshot is read. [Invalid_argument] once
    sound is on: the module started from a copy of the old ones. *)

val run_gus : t -> cycle:int -> unit
(** 카드를 [cycle] 까지 돌리고 IRQ 선을 따른다. 카드가 없으면 아무것도
    하지 않는다. 기계는 걸음의 처음에 {!gus_due} 를 읽고, 그 사이클이
    걸음의 사이클까지 왔으면 DSP 다음에 부른다. 처음에 읽는 까닭은
    {!start_audio} 에 있다. *)

val pulled_in_time : t -> cycle:int -> bool
(** 당겨서 세는 장치(Tandy 칩, Disney 의 FIFO, GUS)가 포트 쪽 시각과
    [cycle](CPU 사이클) 가운데 이른 쪽을 넘어 세지 않았는지. 장치가 없으면
    [true]. 넘어 센 Tandy 칩은 다음 쓰기나 소리를 켤 때, 넘어 센 FIFO 는 다음
    37Ah 쓰기나 379h 읽기 때 [Invalid_argument] 를 낸다. GUS 는
    {!Dos_gus.in_time} 으로 본다. 스냅숏이 저장과 되살리기 때 묻는다. *)

val opl : t -> Dos_opl.t
(** FM 칩의 음색 레지스터. 389h 로 쓴다. Sound Blaster 를 꽂으면 229h 로도
    쓴다. SB Pro 2 와 SB16 의 OPL3 는 38Bh·221h·223h 로도 쓴다. 38Ah(222h)로 고른
    주소는 OPL3 모드(105h bit 0)일 때와 105h 일 때만 둘째 뱅크다(ymfm
    ymf262::write_address_hi). 스냅숏을 되살리면 그 SB 모델의 칩으로 바뀐다. *)

val kbc : t -> Dos_kbc.t
(** 포트 0x60·0x64 의 키보드 컨트롤러. *)

val a20 : t -> Dos_a20.t
(** 8042 와 포트 92h 가 함께 움직이는 A20 게이트. 버스가 이 게이트의 마스크를
    물리 주소마다 씌운다. *)

val palette : t -> (int * int * int) array
(** 256색 DAC — 채널당 6비트. 포트 0x3C8/0x3C9 와 INT 10h AH=10h 이
    같은 배열을 쓴다. *)

val reset_dac : t -> unit
(** DAC 256 자리를 기본값으로, 쓰기·읽기 순번과 PEL 마스크(0x3C6)를
    처음 상태로. INT 10h AH=00h 가 모드를 세울 때 부른다 — 실기 BIOS 가
    그 순간 팔레트를 다시 싣는다. *)

val speaker_on : t -> bool
(** 포트 0x61 의 bit0·bit1 이 둘 다 켜졌다 — 게이트와 데이터가 열렸다.
    소리를 내지는 않고, 하네스가 관측만 한다. *)

(** {1 Sound (RFC 0006)} *)

val start_audio :
  ?channels:Dos_audio.channels -> ?midi:Midi_synth.device -> t -> rate:int -> cycle:int -> unit
(** Samples the PC speaker, the Sound Blaster's DACs, the FM chip, the
    Tandy chip and the parallel-port DAC from [cycle] on, [rate] frames a second, [Mono] unless [channels] says
    otherwise ({!Dos_audio.channels}). The port side's own time is not
    touched: a snapshot is the same with sound on or off. A port access
    that changes the speaker, an FM data write, a mixer write and a DSP
    change at its own cycle first turn the time before it into samples.
    An SB Pro 2's or SB16's mixer scales its DACs and the FM chip, each
    side by its own volume times the master ({!Dos_sb.dac_gains},
    {!Dos_sb.fm_gains}). The FM chip's synthesizer starts from the
    registers as they are, every envelope silent, its sample counter at
    [cycle]'s chip sample ({!Dos_opl_synth.create}). The Tandy chip is
    heard through a copy pulled to [cycle] and walked tick by tick; a
    write to C0h or C1h first turns the time before it into samples, then
    copies the chip again. Its level goes on both sides. The parallel-port
    DAC is heard the same way, through a copy whose waiting samples drain
    where they would have: a write to 378h or 37Ah makes the sound so far
    and copies the DAC again. A
    Disney's copy moves at each 7 kHz drain while samples wait behind its
    front. Its level is an 8-bit SB sample's, on both sides, outside the
    Sound Blaster's mixer.

    The GUS is heard through a copy pulled to [cycle] ({!Dos_gus.listen})
    and walked frame by frame; its level is the voices' sum in their state
    of the moment ({!Dos_gus.level}), each side scaled as the SB's 16-bit
    DAC, outside the SB's mixer. The copy shares the card's DRAM: a DMA
    unit or a 3X7 write first makes the sound up to its own cycle. A 3X5
    write to a voice register, 0Eh or 4Ch ({!Dos_gus.sound_register})
    makes the sound so far, then copies the card again. A copy in reset
    or with its DACs off is silent and not walked. The DSP's changes and
    the GUS's events run in cycle order: before a DSP change makes the
    sound up to its cycle, the GUS's events due by then run. That pull is
    the one machine change sound makes, and it stays inside the step: the
    step's own pull is decided by {!gus_due} read before the DSP runs, so
    the card ends the step where it ends with sound off.

    The MIDI bytes of the MPU-401 (330h) and of the DSP (UART mode and
    38h, {!Dos_sb.on_midi}) also go to a MIDI module of [midi],
    {!Midi_synth.Silent} unless given (RFC 0009). Each byte first turns
    the time before it into samples. The module makes a sample at each of
    the FM chip's ticks, {!Dos_audio.opl2_rate} a second, on the chip's
    grid from cycle 0, so the MT-32's own grid does not move with where
    sound starts. Its left and right go to the two sides at
    {!Dos_audio.midi_level}, outside the SB's mixer. It starts from a copy
    of {!midi_settings} with no note sounding, so what the bytes before
    [cycle] set (an MT-32's timbres, a channel's program) holds. A module
    of a device ({!Midi_synth.kind}) the settings are not of, or with no
    settings, is [Invalid_argument]. *)

val take_audio : t -> cycle:int -> Bytes.t option
(** The frames not taken yet ({!Dos_audio.take}), up to
    [cycle] — or up to the DSP's or the GUS's next event when that is
    earlier, since the next step runs it at its own cycle. [None] when
    {!start_audio} was not called. *)

val audio_clipped : t -> int option
(** How many samples were clipped to the 16-bit range: the mixer's, the
    OPL2's own (its channels summed past 16 bits) and the MIDI module's
    ({!Midi_synth.clipped}). *)

val midi_dropped : t -> Midi_synth.dropped option
(** What the MIDI module did not play ({!Midi_synth.dropped}); [None]
    when {!start_audio} was not called. *)

(** {1 Snapshot} *)

val write_state : Dos_snap_codec.writer -> t -> unit
(** Every field but the RAM and the video adapter, which the machine writes.
    For {!Dos_snapshot}. *)

val read_state : Dos_snap_codec.reader -> t -> unit
(** Overwrites [t] with what {!write_state} wrote. Raises
    [Dos_snap_codec.Invalid] on a value out of range. [t] has no sound
    ({!start_audio} not called), as {!Dos_snapshot.restore} makes it: the
    Sound Blaster and the FM register file are replaced by the saved
    model's, and a running synthesizer would keep the old ones. *)
