# RFC 0009: MIDI 소리 — General MIDI 와 MT-32

- 상태: 제안
- 날짜: 2026-12-12
- 범위: 새 `lib/midi/`(라이브러리 `midi_synth`), 새 `test/midi_*_test/`. 단계 5 에서 `lib/dos_mpu401.ml`, `lib/dos_sb.ml`, `lib/dos_ports.ml`, `lib/dos_machine.ml`, `bin/dosboot.ml`, `bin/dosplay.ml`

## 왜

MPU-401(330h)과 Sound Blaster 의 MIDI UART(22Ch)로 나간 바이트는 버린다. RFC 0006 이 「하지 않는 것」에 MIDI 합성을 적고 별도 RFC 로 미뤘다.

- MPU-401 은 UART 모드만 받는다(`Dos_mpu401`). 바이트는 `Midi_out` 으로 나오고 거기서 끝난다.
- SB DSP 는 34h·35h(UART 모드)와 38h(한 바이트 보내기)를 받는다. 바이트는 버린다(`Dos_sb`).

MIDI 를 고르는 게임은 두 기기 가운데 하나를 고른다. Roland MT-32(1987)와 General MIDI(GM, 1991년 제정)다. 시에라의 SCI 게임은 MT-32 를 먼저 고른다. 두 기기는 같은 바이트에 다른 소리를 낸다. MT-32 용 음악을 GM 으로 틀면 악기가 틀린다. 그래서 둘 다 낸다.

## 목표

1. MIDI 바이트를 받아 PCM 표본을 만드는 라이브러리를 둔다. DOS 기계에 기대지 않는다. ocaml-msx 의 MSX-MIDI 도 같은 라이브러리를 쓸 수 있다.
2. GM 은 운영자가 준 SoundFont 2(SF2) 파일로 낸다.
3. MT-32 는 운영자가 준 control ROM 과 PCM ROM 으로 낸다.
4. 같은 바이트를 같은 표본 자리에 넣으면 같은 표본이 나온다. 맥과 리눅스에서도 같다.
5. 음원 데이터가 없으면 소리를 내지 않는다. 바이트는 받고 표본은 0 이다.
6. 바뀌지 않는 것은 RFC 0006 의 규칙 그대로다.
   - 소리를 켜도 꺼도 기계는 같은 길을 간다. 스냅숏 바이트도 같다.
   - 소리를 켜지 않으면 합성기가 없다. 포트 쓰기에서 `None` 을 한 번 보고 끝난다.

## 하지 않는 것

- **리버브·코러스.** GM 의 CC91·CC93 과 SF2 의 효과 보내기 generator(15·16)는 읽고 버린다. MT-32 의 리버브(Room·Hall·Plate·Tap delay)도 내지 않는다. Munt 의 리버브 모델은 LGPL 이라 옮길 수 없다. 공개 문서에는 다시 쓸 만큼의 내부 구조가 없다.
- **SF2 의 연결 modulator**(source 127, 9.5.4 절), 24비트 표본(`sm24`), SF3(Ogg 압축 표본). 연결 modulator 는 무시한다. `sm24`(표본의 아래 8비트)는 읽지 않고 `smpl` 의 16비트만 쓴다. SF3 는 거절한다.
- **MIDI 입력.** MT-32 의 RQ1(데이터 요청)에 답하지 않는다. 이 기계의 MPU-401 에는 MIDI IN 이 없다.
- **MT-32 의 화면(LCD), 아날로그 출력단의 저역 필터, DAC 비트 수 흉내.**
- **GS·XG 확장.** 뱅크 선택(CC0·CC32)은 SF2 의 뱅크 번호로만 쓴다. GS 의 NRPN 과 SysEx 는 받지 않는다.
- **선 전송 시간.** 31250baud 에서 바이트 하나는 320µs 걸린다. 이 합성기는 바이트를 다음 표본에 바로 쓴다. 256바이트 SysEx 는 실기에서 82ms 걸려 닿지만 여기서는 한 표본 안에 닿는다.

## 근거

| 무엇 | 출처 | 내용 |
|---|---|---|
| MIDI 바이트 | MIDI 1.0 Detailed Specification | running status, realtime 바이트(F8h-FFh)는 어느 바이트 사이에도 낀다, SysEx 는 F7h 나 realtime 아닌 상태 바이트로 끝난다 |
| GM | General MIDI System Level 1 | 동시 발음 24 이상, 채널 10 은 타악기, RPN 0 의 기본 벤드 폭 ±2반음, 받는 컨트롤러 1·7·10·11·64·121·123 |
| SF2 | SoundFont Technical Specification 2.04(2006-02-03, `www.synthfont.com/sfspec24.pdf`, 2026-12-12 받음) | 7장 RIFF 구조와 레코드 크기, 8.1 generator 61개와 기본값, 8.2 modulator 열거, 8.4 기본 modulator 10개, 9.1 합성 모델(엔벨로프·LFO·필터), 9.4 generator 합산, 9.5 modulator 모델 |
| SF2 명세의 오타 | 같은 문서 8.4.5·8.4.6 | CC7 source 를 0x0582 로 적었다. CC=1·index=7 이면 0x0587 이다. CC10 의 목적지를 Initial Attenuation 으로 적었다. 본문은 Pan 이다. 이 구현은 0x0587 과 Pan 을 쓴다 |
| MT-32 주소 지도 | Roland MT-32 Owner's Manual 부록, Munt `Structures.h` | patch temp 03 00 00, rhythm setup 03 01 10, timbre temp 04 00 00, patch memory 05 00 00, timbre memory 08 00 00, system 10 00 00. 음색 하나 246바이트(공통 14 + partial 58 × 4) |
| MT-32 ROM 지도 | Munt `mt32emu/src/Synth.cpp`·`ROMInfo.cpp`(f5b968c, 2026-11-14) | ROM 판별은 파일 SHA-1, 판마다 PCM 표·음색 뱅크 A·B·R·리듬 설정·partial reserve·pan·program 기본값의 주소. PCM ROM 의 16비트 낱말은 비트 순서가 섞여 있다 |
| LA32 파형 | Munt `LA32WaveGenerator.h` 의 설명 | 네모파는 오르는 코사인 토막, 높은 직선, 내리는 코사인 토막, 낮은 직선으로 만든다. 톱니파는 네모파에 같은 주기의 코사인을 곱한다. 공명은 감쇠하는 사인을 더한다 |
| MT-32 pan | Munt `Partial.cpp` | pan 15단계는 선형이다(i × 8192 / 14) |
| 부동소수 결정론 | 로컬 확인(2026-12-12, ocamlopt 5.3.0, arm64) | `let f a b c = a *. b +. c` 가 `fmadd` 한 명령으로 나온다. amd64 는 곱과 덧셈을 따로 반올림한다 |
| 기준 합성기 | 로컬 fluidsynth 2.6.0 | SF2 재생을 귀와 스펙트럼으로 견줄 때만 쓴다. 코드는 보지 않는다(LGPL) |

Munt(mt32emu)는 LGPL-2.1 이상이다. 이 저장소는 MIT 다. Munt 는 동작을 알아내려고 읽고 주석에 출처로 단다. 코드를 옮기거나 번역하지 않는다.

## 설계

### 라이브러리의 경계

- `lib/midi/` 의 dune 라이브러리 `midi_synth`(public_name `ocaml-dos.midi_synth`)다. 표준 라이브러리 밖의 의존성이 없다. 모듈 이름은 저장소 관례대로 `midi_` 로 시작한다.
- 파일을 읽지 않는다. 호스트가 파일 바이트를 `string` 으로 넘기고, 라이브러리는 해석만 한다.
- 모듈:
  - `Midi_parser`: 바이트를 사건(note on, controller, SysEx …)으로 바꾼다.
  - `Midi_tables`: 정수 표(센트 → 배율, 센티벨 → 진폭, 오목·볼록 곡선, 사인).
  - `Midi_channel`: 채널 하나의 상태(프로그램, 뱅크, 컨트롤러, RPN, 벤드, 압력).
  - `Midi_sf2`: SF2 해석.
  - `Midi_gm`: GM 기기(채널 16 개, 목소리, SF2 재생).
  - `Midi_mt32_rom`, `Midi_mt32`, `Midi_mt32_partial`: MT-32 ROM, 메모리와 파트, LA 합성.
  - `Midi_synth`: 기기 하나를 고르고 표본을 내는 얼굴.

### 시간과 표본

- 합성기는 표본을 하나씩 만든다. `sample t` 가 다음 표본을 만들고 `left t`·`right t`·`mono t` 가 그 값을 준다.
- MIDI 바이트는 `byte t b` 로 표본 사이에 들어간다. 바이트의 시각은 그때까지 만든 표본 수다. 그래서 같은 바이트를 같은 표본 번호에 넣으면 같은 표본이 나온다. 이 계약이 「때가 찍힌 바이트」를 대신한다.
- 표본률은 `create` 가 받는 정수 Hz 하나다. 엔벨로프 시간, LFO, 음높이가 모두 이 값으로 표본 수가 된다.
- DOS 는 49716 을 준다. 기계는 OPL2 칩 틱과 같은 격자, 곧 사이클 0 부터 PIT 24틱마다 표본 하나를 받는다. 실제 간격은 49715.92Hz 라 음높이가 0.03센트 낮다. 귀로 가릴 수 없는 차이다.
- 믹서(`Dos_audio`)는 MIDI 표본도 칩 표본처럼 다음 표본까지 유지되는 값으로 받는다. 따로 보간하지 않는다.

### 정수로 합성한다

- 표본을 만드는 길의 연산은 모두 정수다.
- 까닭: arm64 의 ocamlopt 는 `a *. b +. c` 를 `fmadd` 하나로 묶어 한 번만 반올림한다. amd64 는 두 번 반올림한다. float 로 합성하면 맥과 CI 의 표본이 다르다.
- 표는 처음 한 번 float 로 셈하고 정수로 반올림한다. 시험이 모든 칸이 반올림 경계에서 충분히 떨어졌는지 본다. 그러면 libm 이 달라도, `fmadd` 가 끼어도 같은 정수가 나온다. `Dos_opl_tables` 와 같은 방식이다.
- 고정소수 형식:
  - 진폭 배율은 Q30(1.0 = 2^30)이다. 144dB 아래까지 0 이 아닌 값이 남는다.
  - 표본 위치는 정수부와 32비트 소수부를 가진다. 1억 표본(SF2 뱅크 200MB)도 63비트에 들어간다.

### MIDI 해석기

- 채널 메시지 80h-EFh: 데이터 바이트가 8x·9x·Ax·Bx·Ex 는 둘, Cx·Dx 는 하나다. 9x 의 세기 0 은 note off 다.
- running status: 마지막 채널 상태 바이트를 기억한다. 데이터 바이트가 오면 그 상태로 읽는다. SysEx 와 system common(F1h-F6h)은 기억을 지운다. 기억이 없을 때 온 데이터 바이트는 버린다.
- realtime(F8h-FFh)은 어느 바이트 사이에 와도 그 자리에서 버린다. running status 와 진행 중인 SysEx 를 건드리지 않는다. FFh(System Reset)도 버린다.
- SysEx 는 F0h 에서 F7h 까지다. realtime 아닌 상태 바이트가 F7h 보다 먼저 오면 SysEx 가 거기서 끝난다(MIDI 1.0). 끝난 SysEx 는 기기에 넘긴다. 64KB 를 넘는 SysEx 는 통째로 버리고 버린 수를 센다.
- 기기는 이 사건만 본다. 바이트 해석은 GM 과 MT-32 가 같다.

### 기기 고르기

- `Midi_synth.device` 는 셋 중 하나다: `Silent`, `General_midi of Midi_sf2.bank`, `Mt32 of Midi_mt32_rom.t`.
- 기계마다 소리를 켤 때 고른다. `Dos_machine.start_audio` 가 기기를 받는다(단계 5). 기기는 관찰자 쪽에 산다.
- `Silent` 는 바이트를 해석하고 버린다. 표본은 늘 0 이다. MIDI 데이터를 주지 않은 기계가 이렇게 돈다.

### 음원 데이터 찾기

- 저장소에는 음원 데이터를 두지 않는다. 시험은 시험이 만든 작은 SF2 와 ROM 꼴의 바이트만 쓴다.
- 운영자가 폴더 하나를 준다. `dosboot`·`dosplay` 의 `--midi gm|mt32` 와 `--midi-dir DIR` 이다(단계 5).
  - GM: 폴더 안의 `.sf2` 파일 하나를 읽는다. 둘 이상이면 이름을 나열하고 멈춘다. FluidR3_GM 과 MuseScore_General 이 후보다. 둘 다 MIT 로 배포된다.
  - MT-32: `MT32_CONTROL.ROM` 과 `MT32_PCM.ROM` 을 읽는다. 없으면 `CM32L_CONTROL.ROM` 과 `CM32L_PCM.ROM` 을 읽는다. Munt 와 DOSBox 가 쓰는 이름이다.
- control ROM 은 파일 SHA-1 로 판을 가린다. 판마다 주소 지도가 다르다. 모르는 ROM 은 오류로 멈춘다. 반쪽 ROM(둘로 나뉜 덤프)은 받지 않는다.
- `--midi` 를 주고 데이터가 없거나 틀리면 부팅 전에 오류로 멈춘다. 운영자가 요청한 소리를 낼 수 없기 때문이다. `--midi` 를 주지 않으면 `Silent` 다.

### 출력: 왼쪽·오른쪽과 모노

- 합성기는 왼쪽·오른쪽 두 값을 만든다. pan 은 선형이다. 목소리 크기 v, pan p(0 왼쪽 … 1 오른쪽)일 때 L = v × (1 − p), R = v × p 다.
- `mono = L + R` 는 pan 과 상관없이 v 의 합이다. 모노 소비자는 악기가 어디로 pan 돼도 같은 크기로 듣는다.
- MT-32 의 pan 도 선형 15단계다. GM 은 SF2 명세가 pan 법칙을 정하지 않으므로 같은 선형을 쓴다.
- `Dos_audio` 와 masc 는 지금 모노다. 단계 5 는 `mono` 를 쓴다.
- 세 값 모두 16비트 범위로 자르고 자른 표본 수를 센다.

### GM: SF2 재생

- 해석: RIFF `sfbk` → `LIST INFO`(ifil 의 주 버전이 2 인지 본다), `LIST sdta`(`smpl`), `LIST pdta`(phdr·pbag·pmod·pgen·inst·ibag·imod·igen·shdr). 레코드 크기, 끝 레코드, 색인이 앞으로만 가는지 확인한다. 틀리면 `Error` 다.
- 프리셋: 채널 10 은 뱅크 128 을 본다. 다른 채널은 CC0 이 고른 뱅크다. 그 뱅크에 프로그램이 없으면 뱅크 0 의 같은 프로그램, 그것도 없으면 그 음은 소리가 없다.
- 존: 프리셋 존과 악기 존의 건반·세기 범위가 둘 다 맞는 쌍마다 목소리 하나다. 전역 존, 프리셋 generator 를 악기 값에 더하기(9.4), 프리셋에서 쓸 수 없는 generator 무시를 명세대로 한다.
- modulator: 기본 10 개 + 악기 존 + 프리셋 존. 같은 modulator(source·목적지·amount source·변환이 같다)는 안쪽이 바깥을 대신한다(9.5). 컨트롤러가 바뀌면 그 채널의 목소리를 다시 셈한다.
- 목소리 하나:
  - 표본 재생: 4점 보간(Catmull-Rom), 반복 모드 0·1·3, 주소 오프셋(곱 32768 의 coarse 포함), 뿌리음(overridingRootKey 아니면 표본의 원래 음), 음높이 보정, coarse·fine tune, scale tuning.
  - 볼륨 엔벨로프: delay → attack(진폭으로 선형) → hold → decay(dB 로 선형, 1000cB 에 decay 시간) → sustain → release(dB 로 선형, 1000cB 에 release 시간). keynum → hold·decay.
  - 모듈레이션 엔벨로프: 같은 모양, 단위 0-100%. → 음높이, → 필터.
  - LFO 둘: 세모파, delay 와 주파수. mod LFO → 음높이·필터·볼륨, vib LFO → 음높이.
  - 필터: 2극 공명 저역 필터(RBJ cookbook 의 biquad). 차단 주파수는 센트, Q 는 cB 다. 계수는 16표본마다 다시 셈한다.
  - exclusive class: 같은 채널에서 같은 class 의 다른 목소리를 바로 끊는다(하이햇 열림·닫힘).
- 채널: CC 0·32(뱅크), 1, 6·38(데이터), 7, 10, 11, 64(서스테인), 98·99(NRPN 선택, 데이터는 버림), 100·101(RPN 0 벤드 폭, 1 fine tune, 2 coarse tune), 120(소리 끔), 121(컨트롤러 초기화), 123(음 끔). 채널 압력, 키 압력, 피치 벤드.
- 같은 채널에서 이미 울리는 건반을 다시 치면 앞 목소리를 놓는다(release).
- 목소리는 64 개다. GM Level 1 의 24 를 넘고, 존 두 개짜리 스테레오 표본 32 음을 낸다. 모자라면 (1) 빈 목소리, (2) release 중 가장 작은 것, (3) 가장 오래된 것 순으로 가져온다. 순서가 정해져 있어 결정론이 지켜진다.

### MT-32: LA 합성

- ROM:
  - control ROM 64KB(1.xx, CM-32L) 또는 128KB(2.xx). SHA-1 로 판을 가리고 그 판의 지도를 쓴다.
  - PCM ROM 512KB(MT-32) 또는 1MB(CM-32L). 낱말마다 비트 순서를 되돌리고 로그 값을 선형 표본으로 바꾼다.
  - 지도에서 읽는 것: PCM 표(위치·길이·반복·음높이), 음색 뱅크 A·B 64 개씩, 리듬 음색(30 또는 64), 리듬 건반 설정 85 개, partial reserve 9, pan 8, program 8.
- 메모리: 주소 지도의 영역마다 바이트 배열 하나다. patch temp(파트 8 + 리듬), rhythm setup, timbre temp 8, patch memory 128, timbre memory 64, system. 합성기는 음을 칠 때 이 배열에서 매개변수를 읽는다. 실기와 같은 길이다.
- SysEx: `F0 41 dev 16 12 주소(3) 데이터… 체크섬 F7`. 체크섬은 주소와 데이터의 합을 128 로 나눈 나머지가 0 이 되게 하는 값이다. 틀리면 버린다.
  - 장치 번호 10h 는 전역 주소다. 00h-0Fh 는 그 MIDI 채널의 파트에 쓴다. 이때 00 xx xx 는 patch temp, 01 xx xx 는 rhythm setup, 02 xx xx 는 timbre temp 로 옮겨 쓴다(Munt `Synth::writeSysex`).
  - 범위를 넘는 값은 그 칸의 최댓값으로 자른다. 주소 7F xx xx(All Reset)는 ROM 기본값으로 되돌린다.
  - DT1(12h)만 쓴다. RQ1(11h)과 핸드셰이크 명령은 버린다.
- 파트: 멜로디 파트 8 개와 리듬 파트. MIDI 채널은 system 영역의 chanAssign 을 따른다. 전원 직후 2-9 와 10 이다.
- 음색: program change → patch memory → 음색(그룹 A·B 는 ROM, Memory 는 사용자 음색, Rhythm) → timbre temp 로 복사.
- partial: 32 개 고정. 음색 하나는 partial 1-4 개를 쓴다. partial 짝(1·2, 3·4)의 구조 13 가지가 합성(S)·PCM(P)·링 변조를 정한다.
  - 합성 partial: LA32 파형. 네모파와 톱니파, 펄스 폭, TVF 차단이 코사인 토막 길이를 정하고, 공명은 감쇠 사인을 더한다. 진짜 필터가 아니라 파형을 바꾸는 방식이다.
  - PCM partial: ROM 표본을 반복 정보대로 읽는다. TVF 는 PCM partial 에 걸리지 않는다.
  - TVA(음량), TVF(차단), TVP(음높이) 엔벨로프, 피치 LFO, 세기·건반 따라가기, bias point.
- 파트 동작: CC 1(LFO 깊이), 7, 10, 11, 64, 121, 123, program change, 피치 벤드(bender range 는 patch 값). partial 이 모자라면 partial reserve 와 assign mode 대로 가져온다.
- 리버브는 내지 않는다(「하지 않는 것」). system 영역의 리버브 값은 저장만 한다.
- 실기 ROM 으로 확인하지 못한 것은 시험과 커밋에 그대로 적는다. 시험은 시험이 만든 ROM 꼴 바이트로 이 구현의 일관성만 확인한다.

### 스냅숏

- 합성기 상태는 스냅숏에 담지 않는다. RFC 0006 결정 4 의 까닭이 그대로다. masc 가 게임 저장을 형식 45 로 들고 있고 `restore` 는 한 형식만 읽는다.
- 대가가 RFC 0006 보다 크다.
  - 되살린 기계의 합성기는 채널의 프로그램·컨트롤러를 모른다. GM 음악은 게임이 다음 program change 를 보낼 때까지 피아노로 난다.
  - MT-32 는 게임이 SysEx 로 올린 음색을 모른다. 시에라 게임은 시작할 때 한 번만 음색을 올린다. 되살린 뒤의 MT-32 음악은 ROM 기본 음색으로 난다.
- 그래서 라이브러리는 「설정」을 바이트로 내보내고 받는다. 설정은 목소리가 아닌 상태다. GM 은 채널 상태, MT-32 는 메모리 배열 전부다. 이 바이트를 masc 가 게임 저장 옆에 둘지는 「결정할 것」 3 이다.
- 소리를 켜기 전에 나간 바이트도 합성기는 모른다. 음색을 시작할 때 올리는 게임은 부팅 때부터 소리를 켜야 MT-32 음색이 맞다. `dosplay --audio-cmd` 와 `dosboot --audio-out` 은 부팅 때 소리를 켠다.

### 배선(단계 5)

- `Dos_ports` 의 소리 관찰자에 `Midi_synth.t` 를 더한다. 330h 에 MIDI 바이트가 쓰이면 그 사이클까지 소리를 채우고(`catch_up_audio`) 바이트를 넘긴다. SB 의 UART 모드 바이트와 38h 도 같은 길로 간다.
- 믹서는 MIDI 원천을 하나 더 더한다. 이득은 이름 있는 상수다.
- 소리를 켜지 않은 기계는 지금과 같다. MIDI 바이트는 `Midi_out` 에서 끝난다.
- 단계 5 는 다른 작업(RFC 0008 소리 장치)이 바꾼 믹서 위에 쌓는다.

## 단계

각 단계는 PR 하나다.

| 단계 | 내용 | 확인 |
|---|---|---|
| 1 | 이 RFC | 사람 리뷰 |
| 2 | `Midi_parser`, `Midi_tables`, `Midi_channel`, `Midi_synth`(Silent) | running status·realtime 끼어들기·SysEx 끝맺음의 사건 열, 표 칸의 반올림 여유, Silent 의 표본 0 |
| 3 | `Midi_sf2`, `Midi_gm` | 시험이 만든 SF2 로: 음높이(영교차 수), 엔벨로프 시간, 반복 구간, 벤드, CC7·CC11 의 dB, 채널 10 의 뱅크 128, 같은 입력의 같은 표본 |
| 4 | `Midi_mt32_rom`, `Midi_mt32`, `Midi_mt32_partial` | 시험이 만든 ROM 꼴 바이트로: SHA-1 판별, PCM 비트 순서, DT1 쓰기와 체크섬, 업로드한 음색의 음높이·엔벨로프 |
| 5 | 배선과 `--midi`·`--midi-dir` | COM 프로그램이 330h 로 보낸 음의 WAV 값, 소리를 켜도 스텝 수·스냅숏 바이트 같음 |

## 결정할 것

1. **표본률.**
   - 49716Hz, OPL2 칩 틱과 같은 격자(추천): 믹서가 칩 표본처럼 받는다. 새 격자가 없다. SF2 의 44.1kHz 표본과 MT-32 의 32kHz 를 49716Hz 로 다시 표본화한다.
   - 32000Hz(MT-32 의 실제 출력률): MT-32 의 시간 상수가 그대로 맞는다. 믹서에 두 번째 격자와 보간이 든다. GM 에는 득이 없다.
2. **연산.**
   - 정수(추천): 호스트마다 같은 표본. 필터와 보간 코드가 길어진다.
   - float: 코드가 짧다. arm64 와 amd64 의 표본이 다르다.
3. **되살린 뒤의 설정.**
   - 라이브러리는 설정 내보내기·받기를 둔다(이 RFC). masc 가 게임 저장 옆에 설정 바이트를 따로 둔다(추천): 스냅숏 형식은 그대로다. masc 의 저장 형식에 칸이 하나 는다.
   - 아무도 들고 있지 않는다: 되살린 뒤 MT-32 음악이 틀린다. 일이 없다.
   - 스냅숏에 담는다: 형식 번호가 바뀌어 형식 45 저장을 못 읽는다.
4. **MPU-401 intelligent 모드.** 지금 카드는 UART 전용이라 intelligent 모드 명령(트랙, 템포, 타이머)에 답하지 않는다. 그 명령을 쓰는 게임은 답을 기다린다. 단계 5 에서 대상 게임이 그 명령을 쓰는지 먼저 본다. 쓰지 않으면 넣지 않는다.
5. **보간.**
   - 4점 Catmull-Rom(추천): 음을 올려 칠 때 앨리어싱이 선형보다 작다. 목소리마다 표본 넷을 읽는다.
   - 선형: 둘을 읽는다. 고음이 거칠다.
6. **MT-32 판 지원 범위.** 지도는 판 12 개 모두 둔다. 1.xx(초기 MT-32)의 동작이 기준이다. 2.xx 와 CM-32L 의 압축 음색, 64 리듬 음색, 256 PCM 은 읽는다. Munt 가 판마다 다르게 다루는 작은 동작 차이(`ControlROMFeatureSet` 의 quirk 들)는 하나씩 확인하기 전까지 넣지 않는다.
