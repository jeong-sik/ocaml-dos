(* DOS 표면 — INT 21h 와 INT 20h.

   파일 계약: 하네스가 마운트한 것만 보인다. 호스트 경로로 나가는 길은
   없다. 한 이름을 여는 모든 핸들은 메모리 위 버퍼 하나를 같이 쓴다 —
   한 핸들의 쓰기가 다른 핸들의 다음 읽기에 그대로 보인다. 닫을 때마다
   그 버퍼를 마운트 표에 되돌린다 — 같은 세션 안에서 저장하고 다시
   불러오는 게 그래서 된다(게임 세이브). 호스트 디스크의 원본은 바뀌지
   않는다.

   메모리 계약: 프로그램 뒤부터 0x9FFF 까지가 할당 가능한 자리다.
   첫 맞는 자리(first fit)로 준다 — MCB 사슬을 게스트에게 보여주지는
   않는다. 사슬을 직접 훑는 프로그램은 이 모델 밖이고, 그때는 조용히
   틀리는 대신 할당 실패로 답한다. *)

open Dos_state

let dos_version_major = 5
let dos_version_minor = 0
let conv_mem_top = 0x9FFF              (* 비디오 메모리 바로 앞 *)

(* ---------- 이름과 와일드카드 ---------- *)

(* "NAME.EXT" 를 8+3 칸으로. 비교는 여기서만 한다 — 대소문자 무시. *)
let to_8_3 name =
  let name = String.uppercase_ascii name in
  let base, ext =
    match String.rindex_opt name '.' with
    | Some i ->
      (String.sub name 0 i, String.sub name (i + 1) (String.length name - i - 1))
    | None -> (name, "")
  in
  let pad s n =
    if String.length s >= n then String.sub s 0 n
    else s ^ String.make (n - String.length s) ' '
  in
  (pad base 8, pad ext 3)

(* DOS 의 '*' 는 그 칸의 남은 자리를 전부 '?' 로 바꾸는 것과 같다. *)
let expand_stars field =
  let b = Bytes.make (String.length field) ' ' in
  let star = ref false in
  String.iteri
    (fun i c ->
      if !star then Bytes.set b i '?'
      else if c = '*' then begin star := true; Bytes.set b i '?' end
      else Bytes.set b i c)
    field;
  Bytes.to_string b

let matches_pattern ~pattern ~name =
  let pb, pe = to_8_3 pattern and nb, ne = to_8_3 name in
  let pb = expand_stars pb and pe = expand_stars pe in
  let cmp p n =
    let okay = ref true in
    String.iteri (fun i c -> if c <> '?' && c <> n.[i] then okay := false) p;
    !okay
  in
  cmp pb nb && cmp pe ne

(* ---------- 열린 파일 ---------- *)

(* 가장 낮은 빈 번호 — 실기 DOS 가 JFT 에서 첫 빈 칸을 고르는 것과 같다.
   닫은 번호는 다시 쓰이고(표준 핸들 0-4 도), 표가 차면 None (DOS 오류 4).
   규칙은 Dos_state.max_handles 주석. *)
let free_handle t =
  let rec go h =
    if h >= max_handles then None
    else if Hashtbl.mem t.handles h then go (h + 1)
    else Some h
  in
  go 0

let too_many_open_files = 4
let invalid_handle = 6
let file_not_found = 2
let path_not_found = 3
let access_denied = 5
let invalid_function = 1
let error_file_exists = 0x50
let invalid_drive = 15
let removing_current_directory = 16
let no_more_files = 18

(* ---------- 경로 ----------

   게스트가 넘긴 이름은 여기서 한 번 {!Dos_path} 로 읽고, 그 뒤로는 경로
   키만 쓴다. 위 디렉터리가 없으면 "경로 없음"이다. 열기·만들기·EXEC는
   마지막 이름만 잘못됐을 때 "파일 없음"을 돌려준다. *)

let attr_directory = 0x10
let attr_archive = 0x20

let dir_exists t p = p = Dos_path.root || Hashtbl.mem t.dirs (Dos_path.key p)
let file_exists t p = Hashtbl.mem t.host_files (Dos_path.key p)

let guest_path t addr =
  Result.map_error (fun (_ : Dos_path.error) -> path_not_found)
    (Dos_path.parse ~cwd:t.cwd (asciiz_at t addr))

(* A name for a file: its directory exists, and it is not the root. *)
let guest_file_or ~refusal t addr =
  match Dos_path.parse ~cwd:t.cwd (asciiz_at t addr) with
  | Error e -> Error (refusal e)
  | Ok p ->
    (match Dos_path.parent p with
     | Some dir when dir_exists t dir -> Ok p
     | Some _ | None -> Error path_not_found)

(* MS-DOS 4.0 answers a string that is no name in two ways. Deleting,
   renaming, attributes, directories and searches say the path is not
   found, whatever was wrong (FILE.ASM ChModErr, PATH.ASM, SEARCH.ASM
   FindError). *)
let guest_file = guest_file_or ~refusal:(fun (_ : Dos_path.error) -> path_not_found)

(* Opening and creating, EXEC included, share FILE.ASM AccessFile. It
   returns TransPath's own code: file not found when the last component is
   the one that is no name. *)
let accessed_file =
  guest_file_or ~refusal:(function
    | Dos_path.Bad_last_name -> file_not_found
    | Dos_path.Bad_drive | Dos_path.Bad_name | Dos_path.Above_root -> path_not_found)

(* A name opens a device when its last component, up to the first dot, is
   the device's name, whatever directory or extension comes with it: DOS
   treats C:\GAME\NUL.TXT as NUL. Only EMMXXXX0 opens by name here; CON,
   AUX and PRN stay the boot handles. *)
let named_device p =
  match Dos_path.base p with
  | None -> None
  | Some base ->
    let stem = match String.index_opt base '.' with Some i -> String.sub base 0 i | None -> base in
    if stem = device_name Emm then Some Emm else None

(* What a directory directly holds, by the name each shows. *)
let entries_of t dir =
  let under tbl hit =
    Hashtbl.fold
      (fun k _ acc ->
        match Dos_path.of_key k with
        | Some p when Dos_path.parent p = Some dir ->
          (match Dos_path.base p with Some name -> (name, hit k name) :: acc | None -> acc)
        | Some _ | None -> acc)
      tbl []
  in
  under t.host_files (fun k _ -> File_hit k) @ under t.dirs (fun _ name -> Dir_hit name)

let is_empty_dir t dir = entries_of t dir = []

(* The disk AH=36h describes: clusters of 4 sectors of 512 bytes, 8192 of
   them, 4096 free. The files live in memory, so the free count stays the
   same however much is written. A write that needs more new clusters
   than are free fills the disk instead. *)
let bytes_per_sector = 512
let sectors_per_cluster = 4
let cluster_bytes = bytes_per_sector * sectors_per_cluster
let free_clusters = 0x1000
let total_clusters = 0x2000
let clusters bytes = (bytes + cluster_bytes - 1) / cluster_bytes

(* AH=1Bh (default drive) and AH=1Ch (DL: 0 = default, 1 = A, ...): the disk
   AH=36h describes, the older way. AL = sectors per cluster, CX = bytes per
   sector, DX = clusters on the disk, DS:BX -> the media ID byte; AL = FFh
   for a drive that is not there. MS-DOS 4.0 src/DOS/MISC.ASM $SLEAZEFUNC. *)
let allocation_info t ~drive =
  let cpu = t.cpu in
  if drive <> 0 && drive <> default_drive + 1 then Cpu86.set_reg8 cpu 0 0xFF
  else begin
    Cpu86.set_reg16 cpu 0 sectors_per_cluster;
    Cpu86.set_reg16 cpu 1 bytes_per_sector;
    Cpu86.set_reg16 cpu 2 total_clusters;
    Cpu86.set_seg cpu 3 Dos_bios.rom_seg;
    Cpu86.set_reg16 cpu 3 Dos_bios.media_id_off
  end

(* A file position is the dword [sf_position]: AH=42h adds with ADD/ADC
   and stores the sum without looking at its sign (HANDLE.ASM $LSEEK). *)
let position_mask = 0xFFFF_FFFF

(* A device's system file table entry has size 0: devices are open ended
   (MS-DOS 4.0 DOS/MKNODE.ASM). AH=42h from the end lands on the offset. *)
let device_size = 0

let names_file name hd =
  match hd.target with
  | File f -> f.hname = name
  | Device _ -> false

(* AUX and PRN reach the serial and parallel ports through BIOS INT 14h
   and INT 17h, and a port with nothing on it ends in the critical error
   handler, INT 24h. This machine models none of the three, so it stops
   here instead of answering for them. *)
let serial_parallel_needs = "needs INT 14h/17h and INT 24h"

(* The EMM driver answers through INT 67h. AH=3Fh and AH=40h on its handle
   would be its IOCTL-less read and write, which no program here asks for. *)
let emm_needs = "is not read or written; EMS answers through INT 67h"

let device_unmodelled t dev ~needs =
  raise
    (Cpu86.Unsupported
       (Printf.sprintf "INT 21h AH=%02Xh on %s %s" (Cpu86.reg8 t.cpu 4) (device_name dev) needs))

(* A transfer of 0 bytes never reaches the device (DISK.ASM WRTDEV). *)
let unmodelled_transfer t dev ~count ~needs =
  if count = 0 then begin Cpu86.set_reg16 t.cpu 0 0; ok t end
  else device_unmodelled t dev ~needs

(* [name]을 아직 물고 있는 핸들이 있는지 — 살아있는 [t.handles] 뿐 아니라
   EXEC 로 잠든 부모 핸들(자식이 실행되는 동안은 [t.handles] 밖에 있다)도
   센다. 자식이 상속받은 핸들을 닫았다 다시 그 이름을 여는 사이, 부모의
   원래 자리는 여전히 그 이름을 물고 있다고 봐야 한다 — 아니면 그 사이의
   open 이 이미 지워진 공유 버퍼를 못 찾고 새로 하나 만들어, 부모가
   복귀했을 때 둘이 다시 갈라진다. *)
let name_still_claimed t name =
  Hashtbl.fold (fun _ hd acc -> acc || names_file name hd) t.handles false
  || List.exists
       (fun (f : exec_frame) -> List.exists (fun (_, hd) -> names_file name hd) f.parent_handles)
       t.exec_frames

(* [name]이 지금 열려 있으면 그 공유 버퍼를, 아니면 [seed]로 새로 만든
   버퍼를 돌려준다. 같은 이름을 여는 모든 핸들이 이 버퍼 하나를
   가리켜서, 한 핸들의 쓰기가 다른 핸들의 다음 읽기에 그대로 보인다. *)
let shared_buffer t name seed =
  match Hashtbl.find_opt t.open_files name with
  | Some buf -> buf
  | None ->
    let buf = ref seed in
    Hashtbl.replace t.open_files name buf;
    buf

(* The new handle and the buffer it shares with every open of [name]. *)
(* Opens [name] under the free number [h] and returns the buffer it
   shares with every open of [name]. *)
let open_file t h name seed ~access ~inheritable =
  let data = shared_buffer t name seed in
  Hashtbl.replace t.handles h
    { target = File { hname = name; data }; access; inheritable; pos = 0 };
  data

(* 3Ch·5Bh·6Ch 의 몸통: [name] 을 비우거나 새로 만든 파일의 핸들 기록. 새
   파일은 읽고 쓰는 용으로 열리고 자식이 물려받는다(CREATE.ASM). 번호는
   [create_file] 이 붙인다. *)
let create_file_handle t name =
  let data = shared_buffer t name Bytes.empty in
  Hashtbl.replace t.host_files name Bytes.empty;
  (* [shared_buffer] joins a buffer already shared by another live handle on
     [name] instead of seeding a fresh empty one -- create truncates
     regardless, so force it empty here too, visible to whoever else
     already has [name] open. *)
  data := Bytes.empty;
  { target = File { hname = name; data }; access = Read_write; inheritable = true; pos = 0 }

let create_file t h name = Hashtbl.replace t.handles h (create_file_handle t name)

(* AL of AH=3Dh (DOS/FILEMODE.INC): bit 7 keeps the handle from EXEC's
   child, bits 4-6 are the sharing mode, bits 0-3 the access. $Open
   (FILE.ASM) masks bit 7 off; Check_Access_AX (OPEN.ASM) then refuses a
   sharing mode above 40h or an access above 2 with error 0Ch. SHARE is
   not loaded here, so a valid sharing mode changes nothing. *)
let no_inherit_bit = 0x80
let sharing_mask = 0xF0
let last_sharing_mode = 0x40
let access_mask = 0x0F
let invalid_access = 0x0C

let open_mode al =
  let mode = al land lnot no_inherit_bit in
  let access =
    match mode land access_mask with
    | 0 -> Some Read_only
    | 1 -> Some Write_only
    | 2 -> Some Read_write
    | _ -> None
  in
  if mode land sharing_mask > last_sharing_mode then None
  else Option.map (fun access -> (access, al land no_inherit_bit = 0)) access

(* 닫을 때 마운트 표로 되돌린다 — 저장한 파일을 같은 세션에서 다시
   열 수 있어야 게임의 세이브/로드가 성립한다. 공유 버퍼는 같은 이름의
   다른 핸들이 남아 있으면(부모의 잠든 자리 포함) 그대로 두고, 아무도
   안 남았을 때만 지운다 — 다음 open 이 다시 [host_files] 에서 시작하게.
   장치는 표에서 빠지기만 한다. *)
let close_handle t h =
  match Hashtbl.find_opt t.handles h with
  | None -> false
  | Some hd ->
    Hashtbl.remove t.handles h;
    (match hd.target with
     | File { hname; data } ->
       if hname <> "" then begin
         Hashtbl.replace t.host_files hname !data;
         if not (name_still_claimed t hname) then Hashtbl.remove t.open_files hname
       end
     | Device _ -> ());
    true

(* ---------- 메모리 할당 ---------- *)

let block_end (seg, paras) = seg + paras

(* 블록 사이의 빈 틈 (시작, 크기)을 주소 순으로. 마지막은 맨 위 블록에서
   [free_top] 까지다. 블록이 겹치면 크기가 0 이하일 수 있다. *)
let free_gaps t =
  let cursor = ref t.free_base in
  let gaps =
    List.map
      (fun b ->
        let seg, _ = b in
        let gap = (!cursor, seg - !cursor) in
        if block_end b > !cursor then cursor := block_end b;
        gap)
      (List.sort compare t.blocks)
  in
  gaps @ [ (!cursor, t.free_top - !cursor) ]

let largest_free t = List.fold_left (fun acc (_, size) -> max acc size) 0 (free_gaps t)

(* ALLOC.ASM alloc_do_split: AllocMethod 를 1 과 견줘 작으면 first, 같으면
   best, 크면 last. 4.0 은 BL 을 무엇이든 받으니 80h 도 last 다. *)
type fit = First_fit | Best_fit | Last_fit

let best_fit_method = 1

let fit_of_method m =
  if m < best_fit_method then First_fit
  else if m = best_fit_method then Best_fit
  else Last_fit

(* 들어가는 틈 가운데 first 는 맨 앞, best 는 가장 작은 것(크기가 같으면
   앞의 것 — alloc_best 의 JBE), last 는 맨 뒤 틈의 위쪽 끝
   (alloc_do_split_high). *)
let place fit paras gaps =
  match List.filter (fun (_, size) -> size >= paras) gaps with
  | [] -> None
  | first :: rest ->
    let start, size =
      match fit with
      | First_fit -> first
      | Best_fit ->
        List.fold_left (fun best g -> if snd best <= snd g then best else g) first rest
      | Last_fit -> List.fold_left (fun _ g -> g) first rest
    in
    (match fit with
     | First_fit | Best_fit -> Some start
     | Last_fit -> Some (start + size - paras))

(* 자리를 찾기만 한다 — 블록 표를 고치지 않는다. EXEC 는 배치를 정한
   뒤에야 부모 프레임(블록 표 포함)을 찍는다. [allocate] 를 그대로 쓰면
   자식 몫이 프레임에 새어 들어가, 자식이 죽어도 블록이 남는다. *)
let find_free t paras = place First_fit paras (free_gaps t)

let allocate t paras =
  let fit = fit_of_method (rd8 t (sda pre_swap_alloc_method)) in
  match place fit paras (free_gaps t) with
  | Some seg -> t.blocks <- (seg, paras) :: t.blocks; Some seg
  | None -> None

let free_block t seg =
  if List.mem_assoc seg t.blocks then begin
    t.blocks <- List.remove_assoc seg t.blocks;
    true
  end
  else false

let resize_block t seg paras =
  match List.assoc_opt seg t.blocks with
  | None -> Error 9                        (* 잘못된 블록 주소 *)
  | Some cur ->
    if paras <= cur then begin
      t.blocks <- (seg, paras) :: List.remove_assoc seg t.blocks;
      Ok ()
    end
    else begin
      (* 뒤로 늘릴 자리가 있는가 *)
      let limit =
        List.fold_left
          (fun acc (s, _) -> if s > seg && s < acc then s else acc)
          t.free_top
          (List.remove_assoc seg t.blocks)
      in
      if seg + paras <= limit then begin
        t.blocks <- (seg, paras) :: List.remove_assoc seg t.blocks;
        Ok ()
      end
      else Error (limit - seg)             (* 최대 가능 크기를 알린다 *)
    end

(* 실기 DOS 는 .EXE 에 헤더의 maxalloc 만큼(보통 남은 메모리 통째로)
   준다. 힙이 필요한 프로그램은 AH=4Ah 로 제 블록을 줄여 뒤를 내놓고,
   그 다음에야 AH=48h 이 성공한다 — Turbo Pascal 런타임이 정확히 그렇게
   한다. maxalloc 이 큰데도 남는 자리를 비워 두면 4Ah 없이도 할당이 되어
   실기와 다르게 움직인다.
   [~psp_seg] 를 주는 EXEC 자식 경로는 이 함수를 부르지 않는다 — 블록
   표에 이미 부모·상주 프로그램이 있어 통째로 초기화하면 지워진다. *)
let init_memory t ~psp_seg ~block_end =
  t.free_base <- psp_seg;
  t.free_top <- conv_mem_top;
  t.blocks <- [ (psp_seg, block_end - psp_seg) ]

(* PSP 칸(RBIL INT 21/AH=26h 표 01378). 값은 MS-DOS 4.0 MISC.ASM SETMEM·
   $Dup_PDB 가 적는 것이다. *)
let psp_saved_vectors = 0x0A   (* IVT 22h·23h·24h 사본: 종료, Ctrl-Break, 치명 오류 *)
let psp_len = 0x100            (* PSP 크기: 뒤에 COM 이 실린다 *)
let psp_parent = 0x16
let psp_previous = 0x38        (* 이전 PSP. SHARE 가 쓰고 기본은 FFFFFFFFh *)
let psp_dos_call = 0x50        (* INT 21h; RETF — far call 로 부르는 DOS 입구 *)
let dos_call_code = [ 0xCD; 0x21; 0xCB ]
let no_previous_psp = 0xFFFF
let saved_vectors_ivt = 0x22 * 4
let saved_vectors_len = 3 * 4

(* ---------- 로더 ----------

   Dos_machine 이 루트 프로그램을 싣는 데 쓰던 코드가 EXEC 자식도
   싣게 되면서 이리로 옮겨왔다. 배치만 매개변수로 갈린다 — 루트는
   정해진 자리, 자식은 블록 표 위에 얹는다. *)

(* 환경 블록 — PSP+2Ch 가 가리킨다. "이름=값" ASCIIZ 문자열들이 빈
   문자열(NUL 하나)로 끝나고, 그 뒤에 워드 1 과 프로그램 이름(ASCIIZ)이
   온다(MS-DOS 4.0 EXEC.ASM exec_save_environ). C 런타임은 이 이름으로
   argv[0] 을 채우고, 오버레이 관리자는 이 이름으로 자기 EXE 를 다시 연다.

   루트의 환경은 0x500:0 에 둔다(IVT·BDA 위의 스크래치, 블록 표 밖).
   세그먼트가 0 이면 KOEI 로더처럼 AH=49h 로 환경을 지우고 AH=4Ah 로
   줄이는 프로그램이 연쇄로 실패해 EXEC 자리가 안 생긴다(실측). 문자열은
   COMSPEC 과, 카드를 꽂았으면 BLASTER 다(아래). 이름을 모르면 꼬리를 쓰지
   않는다. EXEC 자식은 [child_environment] 로 블록을 따로 받는다. *)
let root_env_seg = 0x500
let root_psp_seg = 0x1000               (* 루트 프로그램의 PSP — COM·EXE 공통 *)
let root_env_room = 0x100                (* 0x500..0x5FF *)
let env_program_count = 1
let env_scan_limit = 0x7FFF              (* EXEC.ASM: at most 32k of environment *)
let error_bad_environment = 10
let error_not_enough_memory = 8

(* 문자열 목록 [list] 뒤에 꼬리(워드 1, [name], NUL)를 붙인 바이트 *)
let environment_bytes ~list ~name =
  let b = Buffer.create (String.length list + String.length name + 3) in
  Buffer.add_string b list;
  Buffer.add_char b (Char.chr env_program_count);
  Buffer.add_char b '\x00';
  Buffer.add_string b name;
  Buffer.add_char b '\x00';
  Buffer.contents b

(* 루트 환경의 첫 문자열은 COMSPEC 이다. 실기는 부팅 때 늘 이 변수를 두고,
   Borland C 의 system() 은 이 변수가 없으면 EXEC 를 부르지도 않고 실패한다
   (Iron Blood 데모의 DEMO.EXE 가 TITLE.EXE 를 이렇게 부른다). 가리키는
   파일이 디스크에 없으면 [exec_program] 의 COMMAND.COM /C 처리가 받는다.

   Sound Blaster 를 꽂은 기계는 BLASTER 를 더한다. 실기는 카드 설치
   프로그램이 AUTOEXEC.BAT 에 SET BLASTER= 를 넣는다. 게임과 사운드
   드라이버는 이 변수로 카드의 포트·IRQ·DMA 를 안다(RFC 0008). MPU-401 을
   함께 꽂았으면 그 포트를 P 로 붙인다. 카드가 없는 기계의 환경은 COMSPEC
   하나 그대로다.

   GUS 를 꽂은 기계는 ULTRASND 와 ULTRADIR 를 더한다. 실기는 GUS 설치
   프로그램이 AUTOEXEC.BAT 에 넣는다. ULTRASND 는 기본 포트, 재생·녹음
   DMA, GF1·MIDI IRQ 다(DOSBox-staging Gus::SetupEnvironment 의 순서. SDK
   2.10 은 변수 이름만 적는다). 이 카드는 2XB 래치와 상관없이 DMA 3 과
   IRQ 5 에 있다(Dos_ports, Dos_pic.Gus). MIDI 는 GF1 과 IRQ 를 같이 쓴다.
   ULTRADIR 은 드라이버와 음색 파일의 폴더다. 그 폴더는 만들지 않는다. *)
let comspec_file = "COMMAND.COM"
let boot_drive_letter = Char.chr (Char.code 'A' + default_drive)
let mpu401_field = Printf.sprintf " P%X" Dos_mpu401.data_port
let gus_dma = 3
let gus_irq = 5
let ultradir_folder = "ULTRASND"
let ultrasnd =
  Printf.sprintf "ULTRASND=%X,%d,%d,%d,%d\x00ULTRADIR=%c:\\%s\x00" Dos_gus.base_port gus_dma gus_dma
    gus_irq gus_irq boot_drive_letter ultradir_folder
let root_env_list t =
  let comspec = Printf.sprintf "COMSPEC=%c:\\%s\x00" boot_drive_letter comspec_file in
  let blaster =
    match Dos_ports.sound_blaster t.ports with
    | None -> ""
    | Some sb ->
      Printf.sprintf "BLASTER=%s%s\x00" (Dos_sb.blaster (Dos_sb.model sb))
        (if Dos_ports.has_mpu401 t.ports then mpu401_field else "")
  in
  let gus = match Dos_ports.gus t.ports with None -> "" | Some _ -> ultrasnd in
  comspec ^ blaster ^ gus ^ "\x00"

(* 루트 환경을 0x500 에 쓴다. [name] 은 C: 루트 디렉터리의 파일 이름이다
   — 이 기계의 루트 프로그램은 거기 있다. 꼬리에는 드라이브와 역슬래시를
   붙인 전체 경로를 쓴다. *)
let write_root_env t ~name =
  let bytes =
    match name with
    | None -> root_env_list t
    | Some file ->
      environment_bytes ~list:(root_env_list t)
        ~name:(Printf.sprintf "%c:\\%s" boot_drive_letter (String.uppercase_ascii file))
  in
  if String.length bytes > root_env_room then
    invalid_arg "program name does not fit the root environment";
  String.iteri (fun i c -> wr8 t ((root_env_seg * 16) + i) (Char.code c)) bytes

(* 환경 문자열 목록의 길이 — 끝의 NUL 두 개까지 센다. EXEC.ASM
   exec_get_environ_len 처럼 0x7FFF 바이트 안에서 찾지 못하면 None. *)
let env_list_length t seg =
  let base = seg lsl 4 in
  let rec scan i =
    if i + 2 > env_scan_limit then None
    else if rd8 t (base + i) = 0 && rd8 t (base + i + 1) = 0 then Some (i + 2)
    else scan (i + 1)
  in
  scan 0

(* EXEC 자식의 환경. [source] 가 0 이면 자식도 환경이 없다
   (exec_check_environ). 아니면 목록을 새 블록에 옮기고 꼬리를 붙인다.
   [name] 은 호출자가 DS:DX 에 준 문자열 그대로다 — EXEC.ASM 은 이름을
   바꾸지 않고 DStrLen 길이(NUL 포함)만큼 옮긴다. 블록은 블록 표에
   들어간다. 실패하면 블록 표를 건드리지 않는다. *)
type child_env = No_environment | Environment of int

let child_environment t ~source ~name =
  if source = 0 then Ok No_environment
  else
    match env_list_length t source with
    | None -> Error error_bad_environment
    | Some len ->
      let list = String.init len (fun i -> Char.chr (rd8 t ((source lsl 4) + i))) in
      let bytes = environment_bytes ~list ~name in
      match allocate t ((String.length bytes + 15) / 16) with
      | None -> Error error_not_enough_memory
      | Some seg ->
        String.iteri (fun i c -> wr8 t ((seg lsl 4) + i) (Char.code c)) bytes;
        Ok (Environment seg)

let env_word = function No_environment -> 0 | Environment seg -> seg

(* PSP 의 고정 칸: INT 20h, 메모리 끝, IVT 사본, 부모, 이전 PSP, DOS 입구.
   MS-DOS 4.0 MISC.ASM SETMEM 이 쓰는 칸이다. *)
let write_psp_header t ~parent ~block_end psp_seg =
  let psp = psp_seg * 16 in
  wr8 t psp 0xCD;                      (* int 20h *)
  wr8 t (psp + 1) 0x20;
  wr16 t (psp + 2) block_end;          (* 가진 메모리의 끝 *)
  for i = 0 to saved_vectors_len - 1 do
    wr8 t (psp + psp_saved_vectors + i) (rd8 t (saved_vectors_ivt + i))
  done;
  wr16 t (psp + psp_parent) parent;
  wr16 t (psp + psp_previous) no_previous_psp;
  wr16 t (psp + psp_previous + 2) no_previous_psp;
  List.iteri (fun i b -> wr8 t (psp + psp_dos_call + i) b) dos_call_code

let write_psp ?(init = true) ?(block_end = conv_mem_top) ~env t psp_seg =
  let psp = psp_seg * 16 in
  (* 자식은 부른 쪽, 루트는 자기 자신이 부모다. COMMAND.COM 처럼 사슬의
     끝이 저를 가리켜, 부모를 따라가는 프로그램이 여기서 멈춘다. *)
  write_psp_header t ~parent:(if init then psp_seg else t.psp_seg) ~block_end psp_seg;
  wr16 t (psp + 0x2C) env;             (* 환경 세그먼트 *)
  wr8 t (psp + 0x80) 0;                (* 커맨드라인 길이 0 *)
  wr8 t (psp + 0x81) 0x0D;
  t.psp_seg <- psp_seg;
  t.dta <- physical psp_seg 0x80;      (* 기본 DTA = PSP:0x80 *)
  if init then init_memory t ~psp_seg ~block_end

(* AH=55h — MS-DOS 4.0 MISC.ASM $Dup_PDB 와 SETMEM. DX = 새 PSP 의 세그먼트,
   SI = 그 블록 바로 위 세그먼트. 현재 PSP 의 앞 100h 바이트를 그대로
   복사한 뒤(환경 세그먼트·커맨드라인·FCB 도 따라간다) 고정 칸을 새로 쓰고,
   부모는 지금의 PSP, 현재 PSP 는 새 것으로 둔다. DTA 는 건드리지 않는다.
   핸들은 이 기계가 PSP 가 아니라 한 표에 두니 따로 복제하지 않는다. *)
let create_child_psp t ~seg ~block_end =
  let src = t.psp_seg * 16 and dst = seg * 16 in
  for i = 0 to psp_len - 1 do wr8 t (dst + i) (rd8 t (src + i)) done;
  write_psp_header t ~parent:t.psp_seg ~block_end seg;
  t.psp_seg <- seg

(* COM: 실기 DOS 는 PSP 를 독립 세그먼트에 준다. 세그 0 에 두면 PSP 가
   IVT·BDA 와 겹쳐 부팅 스텁을 지운다(실측: PSP:0x80 쓰기가 IVT[20h]
   오프셋을 0 으로 만들었다). 세그 0x1000 — DOS 의 오랜 배치.
   자식 COM 은 64KB 블록 한 장을 할당받은 자리에 실린다. *)
let load_com_at ~psp_seg ~child ~env t image =
  let base = (psp_seg * 16) + 0x100 in
  Bytes.blit (Bytes.of_string image) 0 t.mem base (String.length image);
  write_psp ~init:(not child) ~env t psp_seg;
  if child then begin
    t.blocks <- t.blocks @ [ (psp_seg, 0x1000) ];
    t.free_base <- psp_seg
  end;
  Cpu86.set_seg t.cpu 1 psp_seg;
  Cpu86.set_seg t.cpu 3 psp_seg;
  Cpu86.set_seg t.cpu 0 psp_seg;
  Cpu86.set_seg t.cpu 2 psp_seg;
  Cpu86.set_ip t.cpu 0x100;
  Cpu86.set_reg16 t.cpu 4 0xFFFE;
  (* RET 로 돌아오면 PSP 의 INT 20h 로 끝나는 실기 관례 — 스택 맨 위에
     0x0000 을 둔다. *)
  wr16 t ((psp_seg * 16) + 0xFFFE) 0x0000;
  t.exited <- false;
  t.exit_code <- 0

(* ---------- MZ 적재 모듈 ----------

   MS-DOS 4.0 src/DOS/EXEC.ASM 대로 헤더를 읽는다.
   - "MZ" 와 "ZM" 둘 다 EXE 서명이다(exe_valid_signature,
     exe_valid_old_signature).
   - 적재 모듈은 파일의 [헤더, 페이지 수 × 512) 다. 마지막 페이지
     바이트(02h)는 보지 않는다(exec_save_start). 메모리도 이 길이로 센다.
   - 파일이 그보다 짧으면 있는 만큼 싣고, 512 바이트 이상 모자라면 형식
     오류다(exec_read_ok).
   이 기계가 EXEC.ASM 과 다르게 거절하는 것: 고정 헤더(0x1C)보다 짧은
   파일(EXEC.ASM 은 COM 으로 싣는다), 페이지 수가 헤더보다 짧은 것, 파일
   밖으로 나간 재배치 표(EXEC.ASM 은 버퍼에 남은 값을 읽는다). *)
let mz_fixed_header = 0x1C
let mz_page = 512
let mz_reloc_entry = 4

let has_mz_signature image =
  String.length image >= 2
  && ((image.[0] = 'M' && image.[1] = 'Z') || (image.[0] = 'Z' && image.[1] = 'M'))

type mz_module = {
  header_bytes : int;
  load_end : int;     (* 파일에서 실을 끝 — 페이지 끝과 파일 끝 가운데 앞쪽 *)
  load_paras : int;   (* 적재 모듈이 차지하는 메모리 — 페이지 × 32 − 헤더 문단 *)
  reloc_table : int;
  reloc_count : int;
}

(* 헤더가 파일 안의 적재 모듈을 말하지 않는 까닭 *)
type mz_error =
  | Header_too_short          (* 고정 헤더(0x1C)보다 짧다 *)
  | Pages_end_in_header       (* 페이지 수 × 512 가 헤더 크기보다 작다 *)
  | File_short_by_a_page      (* 파일이 페이지 끝보다 512 바이트 이상 짧다 *)
  | Relocations_past_file     (* 재배치 표가 파일 밖으로 나간다 *)

let mz_error_message = function
  | Header_too_short -> "MZ header too short"
  | Pages_end_in_header -> "MZ pages end inside the header"
  | File_short_by_a_page -> "MZ file is a page or more shorter than its header says"
  | Relocations_past_file -> "MZ relocation table runs past the file"

let header_u16 image i = Char.code image.[i] lor (Char.code image.[i + 1] lsl 8)

let mz_module image =
  let len = String.length image in
  if len < mz_fixed_header then Error Header_too_short
  else
    let u16 = header_u16 image in
    let module_end = u16 0x04 * mz_page and header_bytes = u16 0x08 * 16 in
    let reloc_count = u16 0x06 and reloc_table = u16 0x18 in
    if module_end < header_bytes then Error Pages_end_in_header
    else if module_end - len >= mz_page then Error File_short_by_a_page
    else if reloc_table + (reloc_count * mz_reloc_entry) > len then Error Relocations_past_file
    else
      Ok { header_bytes; load_end = min module_end len;
           load_paras = (module_end - header_bytes) / 16; reloc_table; reloc_count }

(* 모듈을 [base] 에 옮기고 재배치 항목마다 그 워드에 [factor] 를 더한다
   (16비트에서 돈다 — wr16 이 하위 16비트만 쓴다). 주소는 20비트에서
   돈다(wr8). *)
let place_mz_module t image m ~base ~factor =
  for i = m.header_bytes to m.load_end - 1 do
    wr8 t (base + i - m.header_bytes) (Char.code image.[i])
  done;
  for i = 0 to m.reloc_count - 1 do
    let e = m.reloc_table + (i * mz_reloc_entry) in
    let addr = base + (header_u16 image (e + 2) lsl 4) + header_u16 image e in
    wr16 t addr (rd16 t addr + factor)
  done

type loadable = Com_image | Exe_image of mz_module

let loadable image =
  if not (has_mz_signature image) then Ok Com_image
  else Result.map (fun m -> Exe_image m) (mz_module image)

(* EXE 가 받는 블록의 크기(문단). MS-DOS 4.0 EXEC.ASM 대로 PSP(10h)와 적재
   모듈 뒤에 maxalloc 문단까지, 메모리가 허락하는 만큼을 더하고 minalloc
   보다 적게 주지는 않는다. 헤더에 maxalloc 을 작게 적은 EXE(다른 프로그램을
   실행하는 런처)는 블록이 작아서 그 위가 비고, 거기에 자식이 실린다.
   자리가 모자라면 있는 만큼 쓴다. 루트의 상한은 메모리 끝이고, 자식의
   상한은 그 위의 다른 블록 앞이다. *)
let exe_block_paras t ~psp_seg ~child m ~minalloc ~maxalloc =
  let limit =
    if child then
      List.fold_left
        (fun acc (s, _) -> if s > psp_seg && s < acc then s else acc)
        t.free_top t.blocks
    else conv_mem_top
  in
  let base = 0x10 + m.load_paras in
  let extra = max minalloc (min maxalloc (limit - psp_seg - base)) in
  min (limit - psp_seg) (base + extra)

(* MZ EXE — 실기 배치. 루트는 COM 과 같은 [root_psp_seg] 에 PSP 를 두고
   블록 하나를 받는다. 크기는 헤더의 maxalloc 이 정한다([exe_block_paras]).
   대부분의 EXE 는 maxalloc 이 0FFFFh 라 남은 메모리를 통째로 받는다. 실기
   DOS 도 가장 낮은 빈 자리에 싣는다. 이 블록을 AH=4Ah 로 줄이면 그 위가
   빈 메모리가 되어 AH=48h 가 성공한다. maxalloc 이 작은 EXE 는 처음부터
   그 위가 비어 있다(Halloween Harry 의 HH1.EXE 가 이렇다).
   예전에는 이미지 끝이 0x9FF0 에 닿게 위쪽에 실었다. 그러면 줄여도 위가
   비지 않아서 MS C 런타임이 환경 복사본(2 문단)을 못 받고 R6009 로,
   Borland C 런타임은 abort 로 끝났다(Snarf·Caves of Thor 실측).
   LZEXE 압축 EXE(ZZT.EXE 실측)도 이 자리에서 풀린다.
   [psp_seg] 를 주면 그 자리에(배치는 호출자 계약). 자식 EXE 도 같은 규칙으로
   블록을 받는다. maxalloc 이 0FFFFh 인 자식은 다시 EXEC 하려면 먼저
   AH=4Ah 로 줄여야 한다. *)
let load_exe_module ?psp_seg ~child ~env t image m =
  let u16 = header_u16 image in
  let exe_ip = u16 0x14 and exe_cs = u16 0x16 in
  let exe_sp = u16 0x10 and exe_ss = u16 0x0E in
  let psp_seg = Option.value psp_seg ~default:root_psp_seg in
  let image_seg = psp_seg + 0x10 in
  let block = exe_block_paras t ~psp_seg ~child m ~minalloc:(u16 0x0A) ~maxalloc:(u16 0x0C) in
  place_mz_module t image m ~base:(image_seg * 16) ~factor:image_seg;
  write_psp ~init:(not child) ~block_end:(psp_seg + block) ~env t psp_seg;
  if child then begin
    t.blocks <- t.blocks @ [ (psp_seg, block) ];
    t.free_base <- psp_seg
  end;
  Cpu86.set_seg t.cpu 1 (image_seg + exe_cs);
  Cpu86.set_ip t.cpu exe_ip;
  Cpu86.set_seg t.cpu 2 (image_seg + exe_ss);
  (* MS-DOS 진입 스택 계약: 스택 꼭대기에 [0, PSP] 쌍을 심는다 —
     프로그램 최상위의 far ret 가 PSP:0000 의 INT 20h(write_psp 가
     심음)로 떨어져 깨끗이 종료하는 CP/M 관례의 계승이다. 심지 않으면
     retf 가 게임 실행 중 남은 찌꺼기(0 과 near-call 반환 주소)를 팝해
     빈 메모리로 점프한다 — 삼국지3 MAIN 의 retf 가 7119:0000(제로
     메모리)로 떨어진 실측. *)
  let sp0 = (exe_sp - 4) land 0xffff in
  let sbase = (image_seg + exe_ss) lsl 4 in
  wr16 t (sbase + ((sp0 + 2) land 0xffff)) psp_seg;
  wr16 t (sbase + sp0) 0;
  Cpu86.set_reg16 t.cpu 4 sp0;
  (* DOS 는 DS/ES 를 PSP 세그먼트로 넘긴다 — 진입점이 곧바로
     mov cx,[PSP+0x0C] 로 읽는다(실측). *)
  Cpu86.set_seg t.cpu 3 psp_seg;
  Cpu86.set_seg t.cpu 0 psp_seg;
  t.exited <- false;
  t.exit_code <- 0

(* 루트 프로그램의 명령줄 꼬리. PSP:80h 가 길이, 81h 부터 글자, 그 뒤에
   0Dh 다(RBIL INT 21/26 PSP 표). COMMAND.COM 은 명령 이름 바로 뒤 글자부터
   CR 까지를 옮긴다(MS-DOS 4.0 TCODE.ASM COMTAIL). "GAME a" 면 꼬리는 앞
   공백을 포함한 " a" 이고 길이는 2 다. 81h..FFh 에 CR 까지 들어가야 하므로
   126 바이트가 끝이다. 꼬리 안에 CR 은 올 수 없다 — COMMAND.COM 은 첫 CR
   에서 멈춘다. *)
let command_tail_room = 126
let carriage_return = '\r'

let check_command_tail tail =
  if String.length tail > command_tail_room then
    invalid_arg "command tail longer than 126 bytes";
  if String.contains tail carriage_return then
    invalid_arg "command tail contains a carriage return"

let write_command_tail t tail =
  let psp = t.psp_seg * 16 in
  wr8 t (psp + 0x80) (String.length tail);
  String.iteri (fun i c -> wr8 t (psp + 0x81 + i) (Char.code c)) tail;
  wr8 t (psp + 0x81 + String.length tail) (Char.code carriage_return)

let load_com ?name ?(tail = "") t image =
  check_command_tail tail;
  write_root_env t ~name;
  load_com_at ~psp_seg:root_psp_seg ~child:false ~env:root_env_seg t image;
  write_command_tail t tail

let load_exe ?name ?(tail = "") t image =
  check_command_tail tail;
  match loadable image with
  | Ok (Exe_image m) ->
    write_root_env t ~name;
    load_exe_module ~child:false ~env:root_env_seg t image m;
    write_command_tail t tail
  | Ok Com_image -> invalid_arg "not an MZ image"
  | Error e -> invalid_arg (mz_error_message e)

(* [load_exe] 가 이 이미지를 받는지 싣기 전에 묻는다. 받으면 메모리에 들어가는
   바이트 수, 아니면 [load_exe] 가 [Invalid_argument] 로 내는 그 글이다. *)
let exe_payload_bytes image =
  match loadable image with
  | Ok (Exe_image m) -> Ok (max 0 (m.load_end - m.header_bytes))
  | Ok Com_image -> Error "not an MZ image"
  | Error e -> Error (mz_error_message e)

(* ---------- EXEC (AH=4Bh) · 자식 종료 ----------

   자식은 같은 기계 위에서 이어서 돈다 — CPU 레지스터와 프로세스
   상태(PSP·DTA·블록 표·핸들)만 갈아끼운다. IVT·BDA·시계는 하드웨어
   그대로 공유한다(TSR 드라이버가 건 벡터가 다음 자식에게 남는 것도
   그래서 자연스럽다). 부모의 재개점은 프레임에 찍어둔 IP 다 — 훅은
   INT 명령의 fetch 가 IP 를 넘긴 뒤에 돌기 때문에 그 값이 곧 'INT
   다음 명령'이다. *)

let snapshot_cpu t =
  let cpu = t.cpu in
  {
    snap_regs = Array.init 8 (Cpu86.reg16 cpu);
    snap_segs = Array.init 4 (Cpu86.seg cpu);
    snap_ip = Cpu86.dump_ip cpu;
    snap_flags = Cpu86.flags cpu;
  }

let restore_cpu t s =
  let cpu = t.cpu in
  Array.iteri (Cpu86.set_reg16 cpu) s.snap_regs;
  Array.iteri (Cpu86.set_seg cpu) s.snap_segs;
  Cpu86.set_ip cpu s.snap_ip;
  Cpu86.set_flags cpu s.snap_flags

(* MZ 자식의 배치 — 실기 DOS 의 EXEC 처럼 남은 자리 맨 아래(first fit)
   에 PSP+이미지+minalloc 을 얹는다. 위로 남는 메모리가 곧 자식 몫이
   되어(MSC 런타임이 PSP+0x02 와 이미지 끝 사이로 환경·argv 공간을
   재니 넉넉해야 한다 — R6009 실측). 루트 적재의 memtop 아래 공식은
   LZEXE 자기 해제 스텁용이고 자식 계약이 아니다. LZEXE 로 묶인 자식은
   이 배치를 기준 삼지 않으므로 아직 계약 밖이다. *)
let exe_child_psp t ~img_paras ~minalloc =
  find_free t (0x10 + img_paras + minalloc)

(* 끝나는 프로세스의 PSP 사본을 IVT 22h-24h 로 되돌린다(MS-DOS 4.0
   PROC.ASM $ABORT). 자식이 건 Ctrl-Break·치명 오류 처리기가 부모에게
   남지 않는다. *)
let restore_saved_vectors t psp_seg =
  for i = 0 to saved_vectors_len - 1 do
    wr8 t (saved_vectors_ivt + i) (rd8 t ((psp_seg * 16) + psp_saved_vectors + i))
  done

(* EXEC 를 거치지 않고 만든 PSP(AH=55h 로 만들어 AH=50h 로 옮겨 탄 로더의
   자식)가 끝날 때 돌아갈 곳. MS-DOS 4.0 CTRLC.ASM reset_environment 는 끝나는
   PSP 의 부모를 현재 PSP 로 되돌리고 그 PSP 의 종료 주소(0Ah)로 돈다.
   부모가 자기 자신인 루트와, 종료 주소가 기본 IRET 스텁(셸로 돌아간다는
   뜻)인 PSP 는 None 이다. 이때 기계가 멈춘다.
   WORKAROUND: SS:SP 와 레지스터를 부모의 INT 21h 시점으로 되돌리지 않고,
   끝난 PSP 의 블록·핸들도 풀지 않는다(블록에 주인이 없다). 종료 주소 쪽이
   스택을 스스로 다시 잡는 로더(DEMO.COM)만 맞다. 근본 해결: INT 21h 마다
   SS:SP 를 현재 PSP 의 2Eh 에 쓰고 레지스터를 그 스택에 저장하며, 블록에
   주인 PSP 를 단다. *)
let foreign_terminate_target t =
  let parent = rd16 t ((t.psp_seg * 16) + psp_parent) in
  if parent = t.psp_seg then None
  else begin
    restore_saved_vectors t t.psp_seg;
    if Dos_bios.ivt_is_iret_stub t 0x22 then None
    else Some (rd16 t (saved_vectors_ivt + 2), rd16 t saved_vectors_ivt, parent)
  end

(* 자식 종료. 프레임이 없으면(루트) 기계가 멈춘다. 있으면 부모를
   되살린다 — [keep] 은 TSR(AH=31h·INT 27h) 이 자기 블록을 남기는
   크기다. 자식이 연 핸들은 닫는다(쓴 데이터는 마운트 표로 돌아간다),
   자식의 블록은 사라지고 TSR 몫만 남는다. *)
let child_exit t ~code ~keep =
  match t.exec_frames with
  | [] ->
    (match foreign_terminate_target t with
     | None ->
       t.exited <- true;
       t.exit_code <- code
     | Some (seg, off, parent) ->
       (* 상주 종료(AH=31h)는 PSP 가 든 블록만 [keep] 문단으로 줄인다. 블록을
          키우지는 않는다: 위 블록과 겹친다 *)
       (match keep with
        | Some paras ->
          t.blocks <- List.map (fun (s, n) -> if s = t.psp_seg then (s, min paras n) else (s, n)) t.blocks
        | None -> ());
       t.last_child_code <- code;
       t.psp_seg <- parent;
       Cpu86.set_seg t.cpu 1 seg;
       Cpu86.set_ip t.cpu off;
       Cpu86.set_flags t.cpu (Cpu86.flags t.cpu lor Cpu86.f_interrupt))
  | f :: rest ->
    t.exec_frames <- rest;
    t.last_child_code <- code;
    (* A handle is the parent's only if the same number still names the
       same record: numbers are reused (lowest free), so a child that closed
       an inherited handle and opened another under that number opened a
       file of its own.
       Close in handle order: two handles on one file each write their bytes
       back, so the order picks which write survives. The table's bucket
       order depends on its insertion history, which differs between a
       machine and one rebuilt from its snapshot. *)
    let inherited h hd =
      match List.assoc_opt h f.parent_handles with
      | Some phd -> phd == hd
      | None -> false
    in
    let opened_by_child =
      List.sort compare
        (Hashtbl.fold (fun h hd acc -> if inherited h hd then acc else h :: acc)
           t.handles [])
    in
    List.iter (fun h -> ignore (close_handle t h)) opened_by_child;
    (* The parent's table comes back as it was: real DOS gives the child a
       copy of the JFT, so a handle the child closed stays open for the
       parent. *)
    List.iter (fun (h, hd) -> Hashtbl.replace t.handles h hd) f.parent_handles;
    (* 상주 종료(31h·INT 27h)는 PSP 블록만 [keep] 으로 줄이고 자식의 다른
       블록(환경, 48h 로 받은 것)은 남긴다(RBIL INT 21/31: "the value in DX
       only affects the memory block containing the PSP"). 그냥 끝나면 자식
       블록이 모두 사라진다. *)
    (match keep with
     | Some paras ->
       t.blocks <- (t.psp_seg, paras) :: List.remove_assoc t.psp_seg t.blocks
     | None -> t.blocks <- f.parent_blocks);
    t.free_base <- f.parent_free_base;
    t.free_top <- f.parent_free_top;
    restore_saved_vectors t t.psp_seg;
    t.psp_seg <- f.parent_psp;
    t.dta <- f.parent_dta;
    restore_cpu t f.parent;
    (* EXEC 에서 돌아온 직후의 값 — AH=4Dh 로도 같은 코드를 읽는다 *)
    Cpu86.set_reg16 t.cpu 0 code;
    set_cf t false;
    finish_service_return t f.parent_service_return

(* INT 21h AX=4B03h — 오버레이 싣기. RBIL INT 21/4B(Table 01591)와 MS-DOS 4.0
   src/DOS/EXEC.ASM 을 따른다. ES:BX 의 파라미터 블록은 [싣는 세그먼트;
   재배치 인수] 두 워드다. 호출자가 마련한 메모리에 싣기만 하고 실행하지
   않는다. PSP·블록 표·핸들은 그대로다. MZ 는 위 [mz_module] 대로 싣고,
   재배치 항목에 재배치 인수를 더한다. MZ 가 아니면 파일 전체를 재배치 없이
   싣는다. EXEC.ASM 은 0FFFFh 바이트를 읽으라 하고, 그만큼 다 읽히면 메모리
   부족(8)으로 답한다(exec_com_file). *)
let com_overlay_read = 0xFFFF

let load_overlay t image =
  let cpu = t.cpu in
  let block = (Cpu86.seg cpu 0 lsl 4) + Cpu86.reg16 cpu 3 in
  let base = rd16 t block lsl 4 in
  let factor = rd16 t (block + 2) in
  match loadable image with
  | Ok Com_image ->
    let len = String.length image in
    if len >= com_overlay_read then fail t 8
    else begin
      String.iteri (fun i c -> wr8 t (base + i) (Char.code c)) image;
      set_cf t false
    end
  | Ok (Exe_image m) -> place_mz_module t image m ~base ~factor; set_cf t false
  | Error (Header_too_short | Pages_end_in_header | File_short_by_a_page
          | Relocations_past_file) -> fail t 11

let stdout_handle = 1
let exec_load_and_run = 0x00
let exec_load_overlay = 0x03

(* DOS 의 콘솔 출력은 BIOS teletype 으로 간다. 텍스트 모드에서는 칸의
   속성을 그대로 두고, 그래픽 모드에서는 이 색(밝은 회색)으로 그린다. *)
let dos_output_color = 0x07

(* ---------- COMMAND.COM /C ---------- *)

(* COMSPEC 의 COMMAND.COM 은 "/C 명령줄" 로 불리면 명령줄을 돌리고 끝난다
   (Borland C 의 system()·QuickBASIC 의 SHELL 이 이렇게 부른다). 디스크에
   COMMAND.COM 이 없으면 호스트가 두 가지 일만 한다.
   - 첫 낱말이 COPY 면 내장 COPY 를 한다(아래 「내장 COPY」). 실기도 내장
     명령을 같은 이름의 파일보다 먼저 찾는다.
   - 아니면 첫 낱말을 .COM·.EXE 파일로 찾아 자식으로 돌리고, 나머지 글을
     자식의 꼬리로 준다. 줄 끝에 `> 파일` 이 있으면 자식의 표준 출력(핸들 1)이
     그 파일이다. 파일은 비워서 만들고, 자식이 끝나면 닫혀 마운트 표로
     돌아간다. `> 파일` 앞의 공백은 꼬리에서 뗀다.
   COPY 말고 다른 내장 명령(DIR, CLS, ECHO ...)·`>>`·`<`·파이프·장치로 가는
   `>`(NUL 등)·배치 파일은 하지 않는다. 그 줄은 AH=4Bh 가 오류 1(지원 안 함)이나
   2(프로그램 없음)로 답한다. 자식의 종료 코드는 AH=4Dh 가 그대로 준다(내장
   COPY 는 0). *)

(* 꼬리 글 "/C 프로그램 인자들" 을 (프로그램 낱말, 인자 글) 로 가른다. 인자
   글은 프로그램 낱말 바로 뒤부터라 앞의 공백이 남는다 — 자식 꼬리에 넘기는
   모양이다. *)
let split_command_line line =
  let n = String.length line in
  let blank i = line.[i] = ' ' || line.[i] = '\t' in
  let rec skip i = if i < n && blank i then skip (i + 1) else i in
  let rec word_end i = if i < n && not (blank i) then word_end (i + 1) else i in
  let sw = skip 0 in
  if sw + 1 < n && line.[sw] = '/' && (line.[sw + 1] = 'C' || line.[sw + 1] = 'c') then begin
    let start = skip (sw + 2) in
    let stop = word_end start in
    if stop = start then None
    else Some (String.sub line start (stop - start), String.sub line stop (n - stop))
  end
  else None

(* 줄 끝의 `> 파일` 을 떼어 (그 앞 글, 파일 낱말) 로 가른다. 앞 글은 `>` 앞의
   공백을 뗀다. 지원하는 것은 표준 출력을 파일 하나로 보내는 `>` 뿐이다.
   `>>`·`<`·`|`, 파일 낱말이 없거나 둘 이상인 줄은 Error 다. *)
let split_stdout_redirect line =
  if String.exists (fun c -> c = '<' || c = '|') line then Error ()
  else
    match String.index_opt line '>' with
    | None -> Ok (line, None)
    | Some i ->
      let n = String.length line in
      let word = String.trim (String.sub line (i + 1) (n - i - 1)) in
      if word = ""
         || String.exists (fun c -> c = '>' || c = ' ' || c = '\t') word
      then Error ()
      else begin
        let rec cut k = if k > 0 && (line.[k - 1] = ' ' || line.[k - 1] = '\t') then cut (k - 1) else k in
        Ok (String.sub line 0 (cut i), Some word)
      end

type command_target = {
  program : Dos_path.t;
  image : Bytes.t;
  args : string;
  stdout_to : string option;  (** `> 파일` 의 파일 낱말 *)
}

type command =
  | Run_program of command_target
  | Copy_files of string  (** COPY 낱말 다음의 글 *)

let copy_command = "COPY"

(* 첫 낱말이 COPY 면 내장 COPY 다. 아니면 프로그램 낱말을 파일로 찾는다.
   확장자가 없으면 .COM 을 먼저, 없으면 .EXE 를 본다(COMMAND.COM 의 순서).
   .COM·.EXE 가 아닌 확장자와 .BAT 는 지원 밖이다. *)
let command_target t line =
  match split_stdout_redirect line with
  | Error () -> Error invalid_function
  | Ok (line, stdout_to) ->
    match split_command_line line with
    | None -> Error invalid_function
    | Some (word, args) when String.uppercase_ascii word = copy_command ->
      if stdout_to = None then Ok (Copy_files args) else Error invalid_function
    | Some (word, args) ->
      let last =
        match String.rindex_opt word '\\' with
        | Some i -> String.sub word (i + 1) (String.length word - i - 1)
        | None -> word
      in
      let find name =
        match Dos_path.parse ~cwd:t.cwd name with
        | Error _ -> None
        | Ok p -> Option.map (fun image -> (p, image)) (Hashtbl.find_opt t.host_files (Dos_path.key p))
      in
      let ends_with ext p =
        match Dos_path.base p with
        | Some b -> Filename.check_suffix b ext
        | None -> false
      in
      let runnable p = ends_with ".COM" p || ends_with ".EXE" p in
      if String.contains last '.' then
        match find word with
        | Some (p, image) when runnable p -> Ok (Run_program { program = p; image; args; stdout_to })
        | Some _ -> Error invalid_function
        | None -> Error file_not_found
      else
        match find (word ^ ".COM"), find (word ^ ".EXE") with
        | Some (p, image), _ | None, Some (p, image) ->
          Ok (Run_program { program = p; image; args; stdout_to })
        | None, None ->
          if find (word ^ ".BAT") <> None then Error invalid_function else Error file_not_found

(* ---------- 내장 COPY ---------- *)

(* 근거는 MS-DOS 4.0 원문(github.com/microsoft/MS-DOS 의 v4.0/src/CMD/COMMAND)
   COPY.ASM·COPYPR1.ASM·COPYPR2.ASM 과 메시지 표 v4.0/src/MESSAGES/USA-MS.MSG
   다. 이 기계의 DOS 는 5.0 이라고 답하지만 5.0 COMMAND.COM 원문이 없어서 4.0 의
   규칙이 5.0 에서도 같다고 본다.

   하는 것:
   - 인자 하나나 둘. 원본은 파일 이름이거나 `*`·`?` 가 든 이름이고 앞에 경로가
     올 수 있다. 대상은 없음(현재 디렉터리), 디렉터리, 파일 이름, 와일드카드
     이름이다.
   - 대상의 `?` 자리에는 원본 이름의 같은 자리 글자가 들어간다. `*` 는 그 칸의
     남은 자리를 모두 `?` 로 바꾼다. 대상의 확장자 칸이 비면 확장자가 없다
     (COPYPR2.ASM BUILDNAME).
   - 대상 파일이 이미 있으면 묻지 않고 덮어쓴다. 4.0 COPY 는 만들기 플래그로
     열기만 한다(COPYPR1.ASM PROCDEST).
   - 원본이 와일드카드면 복사하는 이름을 한 줄씩 보이고(COPY.ASM MELDO) 끝에
     "%9d File(s) copied" 를 쓴다. 원본이 하나도 없으면 "File not found - 이름"
     을 쓰고(COPY.ASM SRCNONEXIST) 같은 끝줄이 이어진다. 메시지 글은 USA-MS.MSG
     에서 가져왔고 "File not found - " 의 " - 이름" 꼴은 기억이다(확인 필요).
   - 원본이 대상과 같은 파일이면 "File cannot be copied onto itself" 를 쓰고
     거기서 멈춘다(COPYPR1.ASM FLSHFIL). 그 앞에 복사한 것은 남는다.
   - 빈 원본은 대상을 지우고 센 수에 넣지 않는다(COPY.ASM CLOSEDEST 는 쓴 것이
     없는 대상을 DestDelete 로 지운다).
   - 파일 하나가 디스크 빈 자리를 넘으면 그 대상을 지우고 "Insufficient disk
     space" 를 쓰고 멈춘다(COPYPR1.ASM COPERR).

   하지 않는 것 — AH=4Bh 가 오류 1 로 답하고 파일은 하나도 건드리지 않는다:
   - `+` 이어붙이기, `/` 스위치, `,;=` 구분자, 인자 0개나 3개 이상.
   - 디렉터리나 장치 이름(CON·NUL ...)이 원본이나 대상인 것. 디렉터리 원본은
     실기가 `디렉터리\*.*` 로 읽는다.
   - 앞 경로가 없는 디렉터리인 것, 만들 이름이 DOS 이름이 못 되는 것, 만들
     이름이 디렉터리 이름과 겹치는 것. 실기가 쓰는 메시지를 확인하지 못했다.
   - 와일드카드 원본에 와일드카드 없는 파일 대상. 실기는 원본을 ^Z 까지 이어
     붙인다(COPYPR2.ASM BUILDDEST).
   - 만들 대상이 원본 목록에 다시 들어올 수 있는 것. 실기는 다음 원본을 AH=12h
     로 이어서 찾아(COPY.ASM SEARCHNEXT) 결과가 디렉터리 항목 순서에 달린다.
   - 열려 있는 파일이 원본이거나 대상인 것. 닫기 전의 쓰기는 호스트 표에 없고,
     실기에서 그 결과가 어떻게 되는지 확인하지 못했다.
   - 표준 출력이나 표준 오류가 콘솔이 아닌 것. 메시지를 둘 곳이 없다. *)

let ( let* ) = Result.bind

let console_write t s =
  String.iter (fun c -> teletype t (Char.code c) dos_output_color) s

(* [count] bytes at the handle's position in its file, byte [i] from
   [byte i]. Returns how many were written: [count], or 0 when the disk has
   no room. CX = 0 sets the file's length to the position, shorter or longer
   (DISK3.ASM WRTEOF). A gap a write leaves reads as 0. *)
let file_write hd data ~count ~byte =
  let len = Bytes.length !data in
  let new_len = if count = 0 then hd.pos else max len (hd.pos + count) in
  if clusters new_len - clusters len > free_clusters then
    (* No room: nothing is written, AX = 0 and CF stays clear
       (DISK3.ASM WRTERR). *)
    0
  else begin
    (* A new buffer each time: the mount table and snapshots may hold the
       old one. *)
    let next = Bytes.make new_len '\000' in
    Bytes.blit !data 0 next 0 (min len new_len);
    for i = 0 to count - 1 do
      Bytes.set next (hd.pos + i) (Char.chr (byte i))
    done;
    data := next;
    hd.pos <- hd.pos + count;
    count
  end

(* AH=02h and AH=09h write to standard output, which is handle 1: the
   console, unless an EXEC with `> file` put a file there. *)
let stdout_put t c =
  match Hashtbl.find_opt t.handles stdout_handle with
  | Some ({ target = File { data; _ }; access = Write_only | Read_write; _ } as hd) ->
    ignore (file_write hd data ~count:1 ~byte:(fun _ -> c))
  | Some _ | None -> teletype t c dos_output_color

let copy_unsupported_chars = "+/,;="

let copy_wild s = String.contains s '*' || String.contains s '?'

let device_stems =
  [ "CON"; "PRN"; "AUX"; "NUL"; "COM1"; "COM2"; "COM3"; "COM4"; "LPT1"; "LPT2";
    "LPT3"; "CLOCK$"; device_name Emm ]

(* 마지막 낱말이 장치를 부르는지. DOS 는 첫 점 앞의 이름만 본다. *)
let names_device last =
  let stem = match String.index_opt last '.' with Some i -> String.sub last 0 i | None -> last in
  List.mem (String.uppercase_ascii stem) device_stems

type copy_operand =
  | Operand_directory of Dos_path.t
  | Operand_name of Dos_path.t * string  (** 디렉터리와 마지막 낱말(와일드카드 가능) *)

(* `SAVE\` 는 SAVE 디렉터리다(COPYPR2.ASM BUILDPATH 가 CHDIR 로 알아본다).
   루트 `\` 와 `C:\` 는 Dos_path 가 그대로 읽는다. *)
let copy_trim_separator token =
  let n = String.length token in
  if n > 1 && token.[n - 1] = '\\' && token.[n - 2] <> ':' && token.[n - 2] <> '\\' then
    String.sub token 0 (n - 1)
  else token

(* 낱말 하나가 무엇을 부르는지. 지원 밖이면 Error. *)
let copy_operand t token =
  if String.exists (String.contains copy_unsupported_chars) token then Error ()
  else if token = "C:" || token = "c:" then Ok (Operand_directory t.cwd)
  else if copy_wild token then
    match Dos_path.parse_pattern ~cwd:t.cwd token with
    | Ok (dir, pattern) when dir_exists t dir && not (names_device pattern) ->
      Ok (Operand_name (dir, pattern))
    | Ok _ | Error _ -> Error ()
  else
    let trimmed = copy_trim_separator token in
    match Dos_path.parse ~cwd:t.cwd trimmed with
    | Error _ -> Error ()
    | Ok p when dir_exists t p -> Ok (Operand_directory p)
    | Ok _ when trimmed <> token -> Error ()  (* 끝의 `\` 는 디렉터리만 뜻한다 *)
    | Ok p ->
      (match Dos_path.parent p, Dos_path.base p with
       | Some dir, Some last when dir_exists t dir && not (names_device last) ->
         Ok (Operand_name (dir, last))
       | Some _, Some _ | Some _, None | None, _ -> Error ())

type copy_dest =
  | To_file of Dos_path.t * string  (** 디렉터리와 이름. 와일드카드가 없다 *)
  | To_pattern of Dos_path.t * string  (** 디렉터리와 11칸(8+3) 틀. `?` 는 원본 글자 *)

(* 이름 8칸 + 확장자 3칸 *)
let copy_base_len = 8
let copy_ext_len = 3
let copy_all_wild = String.make (copy_base_len + copy_ext_len) '?'

let copy_dest t = function
  | None -> Ok (To_pattern (t.cwd, copy_all_wild))
  | Some token ->
    let* operand = copy_operand t token in
    (match operand with
     | Operand_directory dir -> Ok (To_pattern (dir, copy_all_wild))
     | Operand_name (dir, last) when copy_wild last ->
       let base, ext = to_8_3 last in
       Ok (To_pattern (dir, expand_stars base ^ expand_stars ext))
     | Operand_name (dir, last) -> Ok (To_file (dir, last)))

(* BUILDNAME: 틀의 `?` 칸에는 원본 글자를, 공백 칸에는 아무것도 쓰지 않는다.
   확장자 칸이 모두 비면 이름 끝에 점만 남는데, 그 점은 Dos_path 가 뗀다. *)
let copy_target_name pattern name =
  let base, ext = to_8_3 name in
  let fill src off len =
    String.concat ""
      (List.init len (fun i ->
           match pattern.[off + i] with
           | '?' -> if src.[i] = ' ' then "" else String.make 1 src.[i]
           | ' ' -> ""
           | c -> String.make 1 c))
  in
  fill base 0 copy_base_len ^ "." ^ fill ext copy_base_len copy_ext_len

type copy_step = {
  shown : string option;  (** 화면에 보일 원본 이름. 원본이 와일드카드일 때만 있다 *)
  data : Bytes.t;  (** 계획을 세울 때 읽은 원본 내용 *)
  from_key : string;
  to_key : string;
}

type copy_job = {
  no_source : string option;  (** 원본이 하나도 없을 때 "File not found" 에 쓸 이름 *)
  steps : copy_step list;
}

let copy_to_console t =
  List.for_all
    (fun h -> match Hashtbl.find_opt t.handles h with Some { target = Device Con; _ } -> true | _ -> false)
    [ 1; 2 ]

(* 화면에 보이는 원본 이름은 입력한 경로를 그대로 쓴다(COPY.ASM SRCBUF). *)
let copy_shown_prefix token =
  let token = String.uppercase_ascii token in
  match String.rindex_opt token '\\', String.rindex_opt token ':' with
  | None, None -> ""
  | Some i, None | None, Some i -> String.sub token 0 (i + 1)
  | Some i, Some j -> String.sub token 0 (max i j + 1)

(* 지원 밖이면 Error. 파일은 건드리지 않는다. *)
let plan_copy t args =
  let tokens =
    List.filter (( <> ) "")
      (String.split_on_char ' ' (String.map (fun c -> if c = '\t' then ' ' else c) args))
  in
  let* source, dest_token =
    match tokens with
    | [ source ] -> Ok (source, None)
    | [ source; dest ] -> Ok (source, Some dest)
    | [] | _ :: _ :: _ :: _ -> Error ()
  in
  let* () = if copy_to_console t then Ok () else Error () in
  let* src_dir, src_pattern =
    let* operand = copy_operand t source in
    match operand with
    | Operand_directory _ -> Error ()
    | Operand_name (dir, last) -> Ok (dir, last)
  in
  let* dest = copy_dest t dest_token in
  let ambiguous = copy_wild src_pattern in
  let* () = match dest with To_file _ when ambiguous -> Error () | To_file _ | To_pattern _ -> Ok () in
  let prefix = copy_shown_prefix source in
  let found =
    List.sort compare
      (List.filter_map
         (fun (name, hit) ->
           match hit with
           | File_hit key when matches_pattern ~pattern:src_pattern ~name ->
             Option.map (fun data -> (name, key, data)) (Hashtbl.find_opt t.host_files key)
           | File_hit _ | Dir_hit _ -> None)
         (entries_of t src_dir))
  in
  let* () =
    if List.exists (fun (_, key, _) -> Hashtbl.mem t.open_files key) found then Error () else Ok ()
  in
  let rec steps = function
    | [] -> Ok []
    | (name, from_key, data) :: rest ->
      let* target =
        Result.map_error ignore
          (match dest with
           | To_file (dir, last) -> Dos_path.parse ~cwd:dir last
           | To_pattern (dir, pattern) -> Dos_path.parse ~cwd:dir (copy_target_name pattern name))
      in
      let to_key = Dos_path.key target in
      let step = { shown = (if ambiguous then Some (prefix ^ name) else None); data; from_key; to_key } in
      if dir_exists t target || Hashtbl.mem t.open_files to_key then Error ()
      else if to_key = from_key then Ok [ step ]
      else
        let reenters =
          Dos_path.parent target = Some src_dir
          && (match Dos_path.base target with
              | Some made -> matches_pattern ~pattern:src_pattern ~name:made
              | None -> false)
        in
        if reenters then Error ()
        else
          let* more = steps rest in
          Ok (step :: more)
  in
  let* steps = steps found in
  Ok { no_source = (if found = [] then Some (String.uppercase_ascii source) else None); steps }

let copy_count_width = 9

let run_copy t job =
  let say = console_write t in
  let count = ref 0 in
  let rec go = function
    | [] -> ()
    | step :: rest ->
      Option.iter (fun name -> say (name ^ "\r\n")) step.shown;
      let size = Bytes.length step.data in
      if step.from_key = step.to_key then say "File cannot be copied onto itself\r\n"
      else if size = 0 then begin
        Hashtbl.remove t.host_files step.to_key;
        go rest
      end
      else if clusters size > free_clusters then begin
        Hashtbl.remove t.host_files step.to_key;
        say "Insufficient disk space\r\n"
      end
      else begin
        Hashtbl.replace t.host_files step.to_key (Bytes.copy step.data);
        incr count;
        go rest
      end
  in
  Option.iter (fun name -> say ("File not found - " ^ name ^ "\r\n")) job.no_source;
  go job.steps;
  say (Printf.sprintf "%*d File(s) copied\r\n" copy_count_width !count)

(* EPB(ES:BX)의 명령줄 꼬리를 글로 읽는다. 꼬리 포인터가 0:0 이면 None. *)
let epb_tail t =
  let epb = (Cpu86.seg t.cpu 0 lsl 4) + Cpu86.reg16 t.cpu 3 in
  let seg = rd16 t (epb + 4) and off = rd16 t (epb + 2) in
  if seg = 0 && off = 0 then None
  else
    let src = (seg lsl 4) + off in
    Some (String.init (rd8 t src) (fun i -> Char.chr (rd8 t (src + 1 + i))))

(* [image] 를 자식으로 돌린다. [name] 은 환경 꼬리에 들어가는 이름, [tail] 은
   자식 PSP 의 명령줄 꼬리(None 이면 비워 둔다). EPB 의 환경·FCB 는 ES:BX 에서
   읽는다. *)
let exec_image ?stdout_to t ~return_to ~image ~name ~tail =
  let cpu = t.cpu in
  (* EPB(ES:BX) 는 자식 적재 전에 읽는다 — 적재가 ES 를 바꾼다 *)
  let epb = (Cpu86.seg cpu 0 lsl 4) + Cpu86.reg16 cpu 3 in
  let epb_env = rd16 t epb in
  let fcb1_seg = rd16 t (epb + 8) and fcb1_off = rd16 t (epb + 6) in
  let fcb2_seg = rd16 t (epb + 12) and fcb2_off = rd16 t (epb + 10) in
  (* EXEC.ASM 순서: 환경(10·8) → 헤더(11) → 프로그램 자리(8). 뒤에서
     실패하면 환경 블록을 놓는다(exec_bomb → exec_dealloc). EPB 의
     환경이 0 이면 부모의 환경을 옮긴다. *)
  let parent_blocks = t.blocks in
  let source =
    if epb_env <> 0 then epb_env else rd16 t ((t.psp_seg * 16) + 0x2C)
  in
  let give_up code = t.blocks <- parent_blocks; fail t code; Completed in
  match child_environment t ~source ~name with
  | Error code -> fail t code; Completed
  | Ok env ->
  (* 헤더가 파일 안의 적재 모듈을 말하지 않으면(짧은 헤더, 모자란 파일,
     파일 밖 재배치 표) DOS 오류 11(잘못된 형식)로 답한다 — 이 호출만
     실패하고 부모는 그대로 산다. *)
  match loadable image with
  | Error (Header_too_short | Pages_end_in_header | File_short_by_a_page
          | Relocations_past_file) -> give_up 11
  | Ok kind ->
  let placement =
    match kind with
    | Exe_image m ->
      exe_child_psp t ~img_paras:m.load_paras ~minalloc:(header_u16 image 0x0A)
    | Com_image -> find_free t 0x1000
  in
  match placement with
  | None ->
    t.blocks <- parent_blocks;
    Cpu86.set_reg16 cpu 3 (largest_free t);
    fail t error_not_enough_memory; Completed
  | Some psp ->
     t.exec_frames <-
       {
         parent = snapshot_cpu t;
         parent_service_return = return_to;
         parent_psp = t.psp_seg;
         parent_dta = t.dta;
         parent_free_base = t.free_base;
         parent_free_top = t.free_top;
         parent_blocks;
         parent_handles =
           List.sort (fun (a, _) (b, _) -> compare a b)
             (Hashtbl.fold (fun h v acc -> (h, v) :: acc) t.handles []);
       }
       :: t.exec_frames;
     (* The child's table is the parent's without the opens made with
        AL bit 7 ($Dup_PDB, MISC.ASM). Child exit puts them back with
        the rest of [parent_handles]. *)
     Hashtbl.filter_map_inplace
       (fun _ hd -> if hd.inheritable then Some hd else None)
       t.handles;
     (* `> 파일`: 자식의 표준 출력은 그 파일이다. 부모의 표는 위 프레임에
        그대로 있다. 자식이 끝나면 이 핸들은 자식이 연 것이라 닫히고, 쓴
        바이트가 마운트 표로 돌아간다. *)
     Option.iter
       (fun name -> Hashtbl.replace t.handles stdout_handle (create_file_handle t name))
       stdout_to;
     let env = env_word env in
     (match kind with
      | Exe_image m -> load_exe_module ~psp_seg:psp ~child:true ~env t image m
      | Com_image -> load_com_at ~psp_seg:psp ~child:true ~env t image);
     (* 커맨드라인·FCB 를 자식 PSP 에 옮긴다 *)
     let cpsp = t.psp_seg * 16 in
     let copy_dword_into dst seg off n =
       if seg <> 0 || off <> 0 then
         for i = 0 to n - 1 do
           wr8 t (dst + i) (rd8 t ((seg lsl 4) + off + i))
         done
     in
     (match tail with
      | None -> ()
      | Some text ->
        let n = String.length text in
        wr8 t (cpsp + 0x80) n;
        String.iteri (fun i c -> wr8 t (cpsp + 0x81 + i) (Char.code c)) text;
        wr8 t (cpsp + 0x81 + n) 0x0D);
     copy_dword_into (cpsp + 0x5C) fcb1_seg fcb1_off 12;
     copy_dword_into (cpsp + 0x6C) fcb2_seg fcb2_off 12;
     Control_transferred

(* `> 파일` 이 가리키는 파일의 키. 디렉터리가 있어야 하고(없으면 3), 디렉터리
   이름이면 안 된다(5). 장치 이름은 지원 밖이다(1) — 이 기계는 NUL 같은 장치를
   이름으로 열지 못해, 그냥 만들면 이름이 NUL 인 파일이 생긴다. *)
let stdout_redirect_name t word =
  match Dos_path.parse ~cwd:t.cwd word with
  | Error _ -> Error path_not_found
  | Ok p ->
    (match Dos_path.parent p, Dos_path.base p with
     | Some dir, Some last when dir_exists t dir ->
       if names_device last then Error invalid_function
       else if dir_exists t p then Error access_denied
       else Ok (Dos_path.key p)
     | Some _, Some _ | Some _, None | None, _ -> Error path_not_found)

(* INT 21h AH=4Bh — AL=00 불러 실행하기, AL=03 오버레이 싣기. AL=01(불러만)
   은 아직 계약 밖이다: 실패로 답해 조용히 넘어가는 일이 없게 한다. *)
let exec_program t ~return_to =
  let cpu = t.cpu in
  let raw_name = asciiz_at t (seg_off t 3 2) in
  let al = Cpu86.reg8 cpu 0 in
  if al <> exec_load_and_run && al <> exec_load_overlay then begin fail t 1; Completed end
  else
    match accessed_file t (seg_off t 3 2) with
    | Error e -> fail t e; Completed
    | Ok p ->
    match Hashtbl.find_opt t.host_files (Dos_path.key p) with
    | Some img_bytes when al = exec_load_overlay ->
      load_overlay t (Bytes.to_string img_bytes);
      Completed
    | Some img_bytes ->
      exec_image t ~return_to ~image:(Bytes.to_string img_bytes) ~name:raw_name
        ~tail:(epb_tail t)
    | None when al = exec_load_and_run && Dos_path.base p = Some comspec_file ->
      (match Option.to_result ~none:invalid_function (epb_tail t) with
       | Error code -> fail t code; Completed
       | Ok line ->
         match command_target t line with
         | Error code -> fail t code; Completed
         | Ok (Copy_files args) ->
           (match plan_copy t args with
            | Error () -> fail t invalid_function; Completed
            | Ok job ->
              run_copy t job;
              t.last_child_code <- 0;
              ok t;
              Completed)
         | Ok (Run_program target) ->
           let redirect =
             match target.stdout_to with
             | None -> Ok None
             | Some word -> Result.map Option.some (stdout_redirect_name t word)
           in
           (match redirect with
            | Error code -> fail t code; Completed
            | Ok stdout_to ->
              exec_image ?stdout_to t ~return_to ~image:(Bytes.to_string target.image)
                ~name:(Printf.sprintf "%c:\\%s" boot_drive_letter (Dos_path.key target.program))
                ~tail:(Some target.args)))
    | None -> fail t file_not_found; Completed

(* INT 27h — 옛 방식의 상주 종료. DX 는 '마지막 상주 바이트 다음
   오프셋' 이고 블록은 16바이트로 올림한 만큼(마지막 한 칸은 여유)을
   남긴다. *)
let int27 t =
  let dx = Cpu86.reg16 t.cpu 2 in
  child_exit t ~code:0 ~keep:(Some ((dx + 15) / 16 + 1))

(* ---------- findfirst / findnext ---------- *)

let hit_fields t hit =
  match hit with
  | File_hit k ->
    let size = match Hashtbl.find_opt t.host_files k with Some d -> Bytes.length d | None -> 0 in
    let name = match Option.bind (Dos_path.of_key k) Dos_path.base with Some n -> n | None -> k in
    (name, attr_archive, size)
  | Dir_hit name -> (name, attr_directory, 0)

(* DOS 날짜 워드: 상위 7비트 연도-1980, 다음 4비트 월, 하위 5비트 일.
   0x2821 은 2000-01-01 이다. 마운트 표에는 시각이 없어 고정값을 준다. *)
let find_time = 0
let find_date = 0x2821

let fill_find_block t hit =
  let name, attr, size = hit_fields t hit in
  wr8 t (t.dta + 0x15) attr;
  wr16 t (t.dta + 0x16) find_time;
  wr16 t (t.dta + 0x18) find_date;
  wr16 t (t.dta + 0x1A) (size land 0xffff);
  wr16 t (t.dta + 0x1C) ((size lsr 16) land 0xffff);
  String.iteri (fun i c -> wr8 t (t.dta + 0x1E + i) (Char.code c)) name;
  wr8 t (t.dta + 0x1E + String.length name) 0

(* ---------- FCB ---------- *)

let fcb_name t fcb =
  let take n off =
    let b = Buffer.create 12 in
    for i = 0 to n - 1 do
      let c = rd8 t (fcb + off + i) in
      if c <> 0x20 then Buffer.add_char b (Char.chr c)
    done;
    Buffer.contents b
  in
  let base = take 8 1 and ext = take 3 9 in
  if ext = "" then base else base ^ "." ^ ext

(* INT 21h AH=29h — DS:SI 의 글자열을 ES:DI 의 FCB 로(Dos_fcb_parse).
   AL 에 결과를, SI 에 이름 다음 자리를 돌려준다. DI 는 그대로다
   (PARSE.ASM 은 user_SI 만 고친다). 이 기계의 드라이브는 C: 하나다. *)
let parse_fcb_service t =
  let cpu = t.cpu in
  let ds = Cpu86.seg cpu 3 and es = Cpu86.seg cpu 0 and di = Cpu86.reg16 cpu 7 in
  let read off = rd8 t ((ds lsl 4) + (off land 0xffff)) in
  let write i v = wr8 t ((es lsl 4) + ((di + i) land 0xffff)) v in
  let drive_exists n = n = default_drive + 1 in
  let { Dos_fcb_parse.al; next } =
    Dos_fcb_parse.parse (Dos_fcb_parse.options_of_al (Cpu86.reg8 cpu 0))
      ~drive_exists ~read ~write (Cpu86.reg16 cpu 6)
  in
  Cpu86.set_reg8 cpu 0 al;
  Cpu86.set_reg16 cpu 6 next

(* FCB 결과 바이트 — MS_CODE.ASM FCB_Ret_OK·FCB_Ret_Err *)
let fcb_ok = 0
let fcb_error = 0xFF

(* FCBIO 의 결과 — FEOF 1, FTRIM 2. 레코드 일부만 읽으면 둘 다다. *)
type fcb_result = Done | End_of_file | Partial_record

let fcb_result_code = function Done -> 0 | End_of_file -> 1 | Partial_record -> 3

(* FCBIO2.ASM 의 FCBOp 비트를 나눈 것 *)
type fcb_where =
  | Sequential      (* 14h·15h: 블록과 다음 레코드에서, 나아간다 *)
  | Random_record   (* 21h·22h: 랜덤 레코드에서, 나아가지 않는다 *)
  | Random_block    (* 27h·28h: 랜덤 레코드에서 CX 개, 랜덤 레코드도 나아간다 *)

type fcb_dir = Fcb_read | Fcb_write

let fcb_at t = Dos_fcb.locate t (seg_off t 3 2)

(* An FCB names a file in the current directory: the key of [name] there,
   or [None] when [name] is not one DOS can hold. The machine looks the
   name up again at each call, in the directory current then; DOS keeps the
   directory entry's place in the FCB's reserved bytes instead. *)
let fcb_key t name =
  match Dos_path.parse ~cwd:t.cwd name with
  | Ok p -> Some (Dos_path.key p)
  | Error (Dos_path.Bad_drive | Dos_path.Bad_name | Dos_path.Bad_last_name | Dos_path.Above_root) -> None

let fcb_file t fcb =
  match fcb_key t (fcb_name t fcb) with
  | Some k -> Option.map (fun data -> (k, data)) (Hashtbl.find_opt t.host_files k)
  | None -> None

(* DOS 날짜·시각 워드 (Date16): 연도-1980 7비트·월 4·일 5, 시 5·분 6·초/2 5 *)
let dos_date_epoch = 1980
let date16 t =
  let y, m, d, h, mi, s = now_fields t in
  (((y - dos_date_epoch) lsl 9) lor (m lsl 5) lor d, (h lsl 11) lor (mi lsl 5) lor (s / 2))

let set_fcb_size t fcb n =
  wr16 t (fcb + Dos_fcb.file_size) (n land 0xffff);
  wr16 t (fcb + Dos_fcb.file_size + 2) ((n lsr 16) land 0xffff)

let fcb_size t fcb =
  rd16 t (fcb + Dos_fcb.file_size) lor (rd16 t (fcb + Dos_fcb.file_size + 2) lsl 16)

let stamp_fcb t fcb =
  let date, time = date16 t in
  wr16 t (fcb + Dos_fcb.date) date;
  wr16 t (fcb + Dos_fcb.time) time

(* [off] 부터 [count] 레코드를 DTA 로. 마지막 레코드가 덜 찼으면 나머지를
   0 으로 채우고 한 레코드로 센다 (FCBIO 의 TryBlank). *)
let fcb_read_records t data ~off ~record_size ~count =
  let take = max 0 (min (count * record_size) (Bytes.length data - off)) in
  if take > 0 then blit_to_mem t data off t.dta take;
  let whole = take / record_size in
  if take mod record_size <> 0 then begin
    for i = take to ((whole + 1) * record_size) - 1 do wr8 t (t.dta + i) 0 done;
    (whole + 1, Partial_record)
  end
  else (whole, if whole < count then End_of_file else Done)

(* DTA 의 [count] 레코드를 [off] 에 쓴 새 버퍼. 0 레코드면 파일 길이를
   [off] 로 맞춘다 (DOS_Write 의 0 바이트 쓰기). 열 때 받은 버퍼는 마운트
   표의 것과 같으므로 고치지 않고 새로 만든다. *)
let fcb_write_records t data ~off ~record_size ~count =
  let n = count * record_size in
  let len = if n = 0 then off else max (Bytes.length data) (off + n) in
  let out = Bytes.make len '\000' in
  Bytes.blit data 0 out 0 (min len (Bytes.length data));
  for i = 0 to n - 1 do Bytes.set out (off + i) (Char.chr (rd8 t (t.dta + i))) done;
  out

(* FCBIO2.ASM FCBIO. 순차 위치는 [fcbs] 의 바이트 위치에서 읽고, 블록과
   다음 레코드는 그와 맞춰 쓴다. *)
let fcb_io t ~dir ~where =
  let fcb = fcb_at t in
  let record_size = Dos_fcb.record_size_of t fcb in
  let count =
    match where with
    | Random_block -> Cpu86.reg16 t.cpu 1
    | Sequential | Random_record -> 1
  in
  let start =
    match where with
    | Sequential -> Dos_fcb.current t fcb
    | Random_record | Random_block -> Dos_fcb.random t fcb ~record_size
  in
  Dos_fcb.set_current t fcb start;
  let report_count n =
    match where with
    | Random_block -> Cpu86.set_reg16 t.cpu 1 n
    | Sequential | Random_record -> ()
  in
  match Hashtbl.find_opt t.fcbs fcb with
  | None ->
    report_count 0;
    Cpu86.set_reg8 t.cpu 0 fcb_error
  | Some (data, pos) ->
    let off =
      match where with
      | Sequential -> pos
      | Random_record | Random_block -> start * record_size
    in
    let moved, result, data =
      match dir with
      | Fcb_read ->
        let moved, result = fcb_read_records t data ~off ~record_size ~count in
        (moved, result, data)
      | Fcb_write ->
        let out = fcb_write_records t data ~off ~record_size ~count in
        set_fcb_size t fcb (Bytes.length out);
        stamp_fcb t fcb;
        (count, Done, out)
    in
    let next = start + moved in
    (match where with
     | Sequential ->
       Hashtbl.replace t.fcbs fcb (data, off + (moved * record_size));
       Dos_fcb.set_current t fcb next
     | Random_record -> Hashtbl.replace t.fcbs fcb (data, off)
     | Random_block ->
       Hashtbl.replace t.fcbs fcb (data, next * record_size);
       Dos_fcb.set_current t fcb next;
       Dos_fcb.store_random t fcb next
         ~fourth:(rd16 t (fcb + Dos_fcb.record_size) < Dos_fcb.wide_record_limit));
    report_count moved;
    Cpu86.set_reg8 t.cpu 0 (fcb_result_code result)


(* 0Fh. DOS 는 블록만 0 으로 지우고 다음 레코드는 건드리지 않는다. 이
   기계는 순차 위치를 [fcbs] 에 따로 두므로, 둘이 어긋나지 않게 다음
   레코드도 0 으로 지운다. *)
let fcb_open t =
  let fcb = fcb_at t in
  match fcb_file t fcb with
  | Some (_, data) ->
    Hashtbl.replace t.fcbs fcb (data, 0);
    wr8 t (fcb + Dos_fcb.drive) (default_drive + 1);
    wr16 t (fcb + Dos_fcb.record_size) Dos_fcb.default_record_size;
    set_fcb_size t fcb (Bytes.length data);
    Dos_fcb.set_current t fcb 0;
    Cpu86.set_reg8 t.cpu 0 fcb_ok
  | None -> Cpu86.set_reg8 t.cpu 0 fcb_error

(* 10h. 쓴 FCB 면 바이트를 FCB 의 파일 크기까지 마운트 표에 되돌린다.
   열 때 받은 버퍼 그대로면(쓰지 않았으면) 표를 건드리지 않는다 — DOS 도
   쓰지 않은 파일의 디렉터리 항목은 고치지 않는다. 그사이 파일이
   지워졌으면 AL=FF 다 ($FCB_Close: 파일을 찾지 못함). *)
let fcb_close t =
  let fcb = fcb_at t in
  let code =
    match Hashtbl.find_opt t.fcbs fcb with
    | None -> fcb_ok
    | Some (data, _) ->
      Hashtbl.remove t.fcbs fcb;
      (match fcb_file t fcb with
       | None -> fcb_error
       | Some (_, current) when current == data -> fcb_ok
       | Some (name, _) ->
         Hashtbl.replace t.host_files name
           (Bytes.sub data 0 (min (Bytes.length data) (fcb_size t fcb)));
         fcb_ok)
  in
  Cpu86.set_reg8 t.cpu 0 code

(* 23h. 레코드 크기 0 은 128 로 셈하되 고쳐 쓰지 않는다. *)
let fcb_file_size t =
  let fcb = fcb_at t in
  match fcb_file t fcb with
  | None -> Cpu86.set_reg8 t.cpu 0 fcb_error
  | Some (_, data) ->
    let record_size =
      match rd16 t (fcb + Dos_fcb.record_size) with
      | 0 -> Dos_fcb.default_record_size
      | n -> n
    in
    let records = Dos_fcb.records_for ~record_size (Bytes.length data) in
    Dos_fcb.store_random t fcb records ~fourth:((records lsr 24) land 0xFF <> 0);
    Cpu86.set_reg8 t.cpu 0 fcb_ok

(* 24h. 레코드 크기를 GetRecSize 로 고치지 않고 그대로 비교한다. *)
let fcb_set_random t =
  let fcb = fcb_at t in
  Dos_fcb.store_random t fcb (Dos_fcb.current t fcb)
    ~fourth:(rd16 t (fcb + Dos_fcb.record_size) < Dos_fcb.wide_record_limit);
  Cpu86.set_reg8 t.cpu 0 fcb_ok

(* ---------- FCB 지우기·이름 바꾸기 ---------- *)

(* TransFCB 가 거절하는 글자 — FCB.ASM CharType 에서 fFCB 가 꺼진 것.
   20h 아래 제어 문자도 거절한다. *)
let fcb_bad_chars = "\"/\\[]:<|>+=;,"
let fcb_first_name_char = 0x20
let fcb_name_len = 8
let fcb_fields_len = 11

(* 이름 8 칸 + 확장자 3 칸을 대문자로 읽는다. 쓸 수 없는 글자가 있거나
   이름 칸이 비었으면 None 이다 (TransFCB → BadPack). '*' 는 그 칸의 남은
   자리를 '?' 로 채운다 (NameTrans). *)
let fcb_pattern_at t field =
  let raw =
    String.init fcb_fields_len (fun i -> Char.uppercase_ascii (Char.chr (rd8 t (field + i))))
  in
  let bad c = Char.code c < fcb_first_name_char || String.contains fcb_bad_chars c in
  let name = String.sub raw 0 fcb_name_len
  and ext = String.sub raw fcb_name_len (fcb_fields_len - fcb_name_len) in
  if String.exists bad raw || String.trim name = "" then None
  else Some (expand_stars name ^ expand_stars ext)

let fcb_fields name = let base, ext = to_8_3 name in base ^ ext

let fcb_matches pattern name =
  let n = fcb_fields name in
  let rec go i = i = fcb_fields_len || ((pattern.[i] = '?' || pattern.[i] = n.[i]) && go (i + 1)) in
  go 0

let name_of_fcb_fields f =
  let trim_right s =
    let n = ref (String.length s) in
    while !n > 0 && s.[!n - 1] = ' ' do decr n done;
    String.sub s 0 !n
  in
  let base = trim_right (String.sub f 0 fcb_name_len)
  and ext = trim_right (String.sub f fcb_name_len (fcb_fields_len - fcb_name_len)) in
  if ext = "" then base else base ^ "." ^ ext

(* DIR.ASM: 무시하는 비트(읽기 전용·보관·장치)를 뺀 검색 속성이 볼륨 비트
   하나뿐이면 볼륨 레이블만 찾는다. 이 기계에는 볼륨 레이블이 없다. *)
let attr_ignore = 0x61
let attr_volume_id = 0x08

(* 현재 디렉터리에서 패턴에 맞는 파일을 디렉터리 순서(이름순 — 4Eh 와
   같다)로: (키, 이름, 바이트) *)
let fcb_sources t addr pattern =
  if Dos_fcb.search_attribute t addr land lnot attr_ignore = attr_volume_id then []
  else
    List.sort compare
      (List.filter_map
         (fun (name, hit) ->
           match hit with
           | File_hit k when fcb_matches pattern name ->
             Option.map (fun data -> (k, name, data)) (Hashtbl.find_opt t.host_files k)
           | File_hit _ | Dir_hit _ -> None)
         (entries_of t t.cwd))

(* 13h. 하나라도 지우면 성공이다 (DELETE.ASM). *)
let fcb_delete t =
  let addr = seg_off t 3 2 in
  let code =
    match fcb_pattern_at t (Dos_fcb.locate t addr + Dos_fcb.name) with
    | None -> fcb_error
    | Some pattern ->
      (match fcb_sources t addr pattern with
       | [] -> fcb_error
       | found ->
         List.iter (fun (k, _, _) -> Hashtbl.remove t.host_files k) found;
         fcb_ok)
  in
  Cpu86.set_reg8 t.cpu 0 code

(* 11h·12h 가 DTA 에 쓰는 것 (SEARCH.ASM $DIR_SEARCH_FIRST SearchSet).
   확장 FCB 면 FFh, 0 다섯 개, 검색 속성이 먼저 온다. 그다음이 드라이브
   바이트(FCB 의 값, 0 이면 현재 드라이브)와 32 바이트 디렉터리 항목이다:
   이름 8 + 확장자 3, 속성, 예약 10, 시각, 날짜, 첫 클러스터, 크기. 이
   기계에는 클러스터가 없어 첫 클러스터는 0 이다. *)
let fcb_write_find_result t addr hit =
  let name, attr, size = hit_fields t hit in
  let fcb = Dos_fcb.locate t addr in
  let drive_byte =
    match rd8 t (fcb + Dos_fcb.drive) with 0 -> default_drive + 1 | d -> d
  in
  let at = ref t.dta in
  let put8 v = wr8 t !at v; incr at in
  let put16 v = wr16 t !at v; at := !at + 2 in
  if fcb <> addr then begin
    put8 0xFF;
    for _ = 1 to 5 do put8 0 done;
    put8 (Dos_fcb.search_attribute t addr)
  end;
  put8 drive_byte;
  String.iter (fun c -> put8 (Char.code c)) (fcb_fields name);
  put8 attr;
  for _ = 1 to 10 do put8 0 done;
  put16 find_time;
  put16 find_date;
  put16 0;
  put16 (size land 0xffff);
  put16 ((size lsr 16) land 0xffff)

(* 11h. 패턴에 맞는 첫 파일을 DTA 에 쓰고 나머지는 12h 몫으로 둔다. 4Eh 와
   같은 find_queue 를 쓴다 — 한 번에 하나만 찾는다. *)
let fcb_find_first t =
  let addr = seg_off t 3 2 in
  let code =
    match fcb_pattern_at t (Dos_fcb.locate t addr + Dos_fcb.name) with
    | None -> t.find_queue <- []; fcb_error
    | Some pattern ->
      (match List.map (fun (k, _, _) -> File_hit k) (fcb_sources t addr pattern) with
       | [] -> t.find_queue <- []; fcb_error
       | first :: rest ->
         t.find_queue <- rest;
         fcb_write_find_result t addr first;
         fcb_ok)
  in
  Cpu86.set_reg8 t.cpu 0 code

(* 12h. 11h 이 남긴 다음 파일. *)
let fcb_find_next t =
  let addr = seg_off t 3 2 in
  let code =
    match t.find_queue with
    | [] -> fcb_error
    | next :: rest ->
      t.find_queue <- rest;
      fcb_write_find_result t addr next;
      fcb_ok
  in
  Cpu86.set_reg8 t.cpu 0 code

(* 17h. 새 이름의 '?' 자리에는 원래 이름의 글자가 들어간다 (NEW_RENAME).
   새 이름이 이미 있으면 거기서 멈추고, 앞에서 바꾼 것은 그대로 둔다
   (RENAME.ASM BAD_ACC). *)
let fcb_rename t =
  let addr = seg_off t 3 2 in
  let fcb = Dos_fcb.locate t addr in
  let code =
    match
      ( fcb_pattern_at t (fcb + Dos_fcb.name),
        fcb_pattern_at t (fcb + Dos_fcb.rename_target) )
    with
    | None, _ | _, None -> fcb_error
    | Some pattern, Some target ->
      let rec go = function
        | [] -> fcb_ok
        | (old, name, data) :: rest ->
          let source = fcb_fields name in
          let fresh =
            fcb_key t
              (name_of_fcb_fields
                 (String.mapi (fun i c -> if c = '?' then source.[i] else c) target))
          in
          (match fresh with
           | Some k when not (Hashtbl.mem t.host_files k || Hashtbl.mem t.dirs k) ->
             Hashtbl.remove t.host_files old;
             Hashtbl.replace t.host_files k data;
             go rest
           | Some _ | None -> fcb_error)
      in
      (match fcb_sources t addr pattern with
       | [] -> fcb_error
       | found -> go found)
  in
  Cpu86.set_reg8 t.cpu 0 code

(* 16h. 있으면 비우고 없으면 만든다. '?' 가 든 이름은 만들 수 없다
   (MKNODE: 이름이 없고 메타 문자가 있으면 경로 에러). 볼륨 레이블을 만드는
   확장 FCB 는 이 기계에 레이블이 없어 거절한다. *)
let fcb_create t =
  let addr = seg_off t 3 2 in
  let fcb = Dos_fcb.locate t addr in
  let code =
    match fcb_pattern_at t (fcb + Dos_fcb.name) with
    | Some fields
      when (not (String.contains fields '?'))
           && Dos_fcb.search_attribute t addr land attr_volume_id = 0 ->
      (match fcb_key t (name_of_fcb_fields fields) with
       | Some k when not (Hashtbl.mem t.dirs k) ->
      let empty = Bytes.empty in
      Hashtbl.replace t.host_files k empty;
      Hashtbl.replace t.fcbs fcb (empty, 0);
      wr8 t (fcb + Dos_fcb.drive) (default_drive + 1);
      wr16 t (fcb + Dos_fcb.record_size) Dos_fcb.default_record_size;
      set_fcb_size t fcb 0;
      stamp_fcb t fcb;
      Dos_fcb.set_current t fcb 0;
      fcb_ok
       | Some _ | None -> fcb_error)
    | Some _ | None -> fcb_error
  in
  Cpu86.set_reg8 t.cpu 0 code

(* ---------- 콘솔 입력 ---------- *)

(* An empty ring is absence, never a completed zero-valued input. *)
let console_read t =
  if key_pending t then begin
    t.kbd_wait <- false;
    Some (pop_key t)
  end
  else begin
    starve t;
    None
  end

let ascii_of_key w =
  let a = w land 0xff in
  if a = 0 then 0 else a

(* 실기 DOS 콘솔 입력은 바이트 스트림이다 — 확장키(방향키 등, ascii=0)는
   첫 읽기에 0x00, 다음 읽기에 스캔코드를 반환한다(MS-DOS AH=01/07/08
   계약). 링은 단어 단위라 스캔을 잠시 여기에 걸어 두었다가 다음 읽기로
   내준다. 게스트 왕복 테스트가 이 계약을 지킨다. *)
let ext_read t =
  if t.ext_scan_pending <> 0 then begin
    let sc = t.ext_scan_pending in
    t.ext_scan_pending <- 0;
    t.kbd_wait <- false;
    Some sc
  end
  else
    match console_read t with
    | Some w ->
      let a = w land 0xff and sc = w lsr 8 in
      if a = 0 && sc <> 0 then begin
        t.ext_scan_pending <- sc;
        Some 0
      end
      else Some a
    | None -> None

type line_result = Line_complete of string | Line_waiting of line_input

let echo_line_character t c =
  if c = 0x09 then begin
    let col, _ = get_cursor t in
    let width = 8 - (col mod 8) in
    for _ = 1 to width do teletype t 0x20 dos_output_color done;
    width
  end
  else if c < 0x20 then begin
    teletype t 0x5e dos_output_color;
    teletype t (c + 0x40) dos_output_color;
    2
  end
  else begin teletype t c dos_output_color; 1 end

let erase_line_character t width =
  for _ = 1 to width do
    let col, row = get_cursor t in
    let col, row = if col > 0 then col - 1, row
      else if row > 0 then cols t - 1, row - 1 else 0, 0 in
    write_char_only t ~page:(active_page t) ~col ~row 0x20 ~color:dos_output_color;
    set_cursor t col row
  done

let rec read_line t ~capacity line =
  match console_read t with
  | None -> Line_waiting line
  | Some w ->
    let c = ascii_of_key w in
    match c, line.echo_widths with
    | 0x0d, _ -> teletype t 0x0d dos_output_color; Line_complete line.text
    | (0x08 | 0x7f), width :: widths ->
      erase_line_character t width;
      read_line t ~capacity
        { text = String.sub line.text 0 (String.length line.text - 1); echo_widths = widths }
    | (0x00 | 0x08 | 0x7f), _ -> read_line t ~capacity line
    | 0x0a, _ ->
      if line.text <> "" then begin
        teletype t 0x0d dos_output_color;
        teletype t 0x0a dos_output_color
      end;
      read_line t ~capacity line
    | _, _ when String.length line.text >= capacity - 1 ->
      teletype t 0x07 dos_output_color; (* Full buffers still wait for CR or an editing key. *)
      read_line t ~capacity line
    | _, _ ->
      let width = echo_line_character t c in
      read_line t ~capacity
        { text = line.text ^ String.make 1 (Char.chr c); echo_widths = width :: line.echo_widths }

let return_console_bytes t ~destination ~length =
  let count = min length (String.length t.console_pending) in
  String.iteri (fun i c -> wr8 t (destination + i) (Char.code c))
    (String.sub t.console_pending 0 count);
  t.console_pending <- String.sub t.console_pending count (String.length t.console_pending - count);
  Cpu86.set_reg16 t.cpu 0 count;
  ok t;
  Completed

let resume_input t request =
  match request with
  | Read_character { echo } ->
    (match ext_read t with
     | None -> Awaiting_input (Dos_input request)
     | Some c ->
       Cpu86.set_reg8 t.cpu 0 c;
       if echo && c <> 0 then teletype t c dos_output_color;
       Completed)
  | Read_buffered_line ({ base; capacity; line } as input) ->
    (match read_line t ~capacity line with
     | Line_waiting line -> Awaiting_input (Dos_input (Read_buffered_line { input with line }))
     | Line_complete text ->
       wr8 t (base + 1) (String.length text);
       String.iteri (fun i c -> wr8 t (base + 2 + i) (Char.code c)) (text ^ "\r");
       Completed)
  | Read_console_line ({ destination; length; line } as input) ->
    (match read_line t ~capacity:console_line_capacity line with
     | Line_waiting line -> Awaiting_input (Dos_input (Read_console_line { input with line }))
     | Line_complete text ->
       teletype t 0x0a dos_output_color;
       t.console_pending <-
         if String.length text > 0 && text.[0] = '\026' then "" else text ^ "\r\n";
       return_console_bytes t ~destination ~length)

(* ---------- 시각과 날짜: MS-DOS 4.0 MSCLOCK.ASM·TIME.ASM ---------- *)

(* $SET_DATE·$SET_TIME 이 거절할 때 AL *)
let bad_clock_value = 0xFF

(* TIM$READ 가 INT 1Ah AH=00h 로 하는 일: 틱을 읽고 자정 넘김 표시를
   지운다. 표시가 있으면 날짜를 하루 넘긴다(표시가 2 여도 하루다). *)
let read_clock t =
  if rd8 t bda_midnight <> 0 then t.dos_days <- Dos_clock.next_day t.dos_days;
  wr8 t bda_midnight 0;
  read_ticks t

(* TIM$WRIT 가 INT 1Ah AH=01h 로 하는 일: 틱을 쓴다. AH=01h 는 자정 넘김
   표시도 지우지만, 부르는 쪽(2Bh·2Dh)이 바로 앞에서 read_clock 으로 이미
   지웠다. *)
let write_clock t ~days ~ticks =
  write_ticks t ticks;
  t.dos_days <- days

(* 부팅 때 DOS 가 RTC 날짜를 읽어 날 수를 정한다(READCLOC.INC
   read_real_date). read_real_date 는 그 전에 자정 넘김을 버리는데, 이
   기계에서는 Dos_bios.set_ticks_from_clock 이 먼저 지운다. *)
let set_date_from_clock t =
  let year, month, day, _, _, _ = now_fields t in
  match Dos_clock.date_of_fields ~year ~month ~day with
  | Some d -> t.dos_days <- Dos_clock.days_of_date d
  | None ->
    invalid_arg
      (Printf.sprintf "DOS date %04d-%02d-%02d is outside 1980-01-01..2099-12-31"
         year month day)

(* ---------- INT 21h ---------- *)

(* AH=6Ch 확장 열기 — MS-DOS 4.0 FILE.ASM $Extended_Open, 상수는
   FILEMODE.INC. DX 의 아래 4 비트는 파일이 있을 때(0 실패, 1 열기,
   2 비우고 열기), 위 4 비트는 없을 때(0 실패, 1 만들기) 할 일이다.
   FE00h 비트가 켜졌거나, 둘 다 실패거나, 범위를 넘으면 에러 1. *)
let ext_reserved_bits = 0xFE00
let ext_exists_mask = 0x0F
let ext_absent_mask = 0xF0

type if_exists = Exists_fail | Exists_open | Exists_replace
type if_absent = Absent_fail | Absent_create
type ext_action = Opened | Created | Replaced

(* CX 로 돌려주는 값: action_opened·action_created_opened·
   action_replaced_opened *)
let ext_action_code = function Opened -> 1 | Created -> 2 | Replaced -> 3

let parse_ext_flag dx =
  let if_exists =
    match dx land ext_exists_mask with
    | 0 -> Some Exists_fail
    | 1 -> Some Exists_open
    | 2 -> Some Exists_replace
    | _ -> None
  and if_absent =
    match dx land ext_absent_mask with
    | 0x00 -> Some Absent_fail
    | 0x10 -> Some Absent_create
    | _ -> None
  in
  if dx land ext_reserved_bits <> 0 then None
  else
    match if_exists, if_absent with
    | Some Exists_fail, Some Absent_fail -> None
    | Some e, Some a -> Some (e, a)
    | None, _ | _, None -> None

(* 이름은 DS:SI. 열기 모드(BX)와 속성(CL)은 3Dh·3Ch 처럼 보지 않는다.
   디렉터리 이름이면 3Ch·3Dh 와 같이 접근 거부다. *)
let extended_open t =
  let cpu = t.cpu in
  match parse_ext_flag (Cpu86.reg16 cpu 2) with
  | None -> fail t invalid_function
  | Some (if_exists, if_absent) ->
    (match accessed_file t (seg_off t 3 6) with
     | Error e -> fail t e
     | Ok p ->
       let name = Dos_path.key p in
       let opened action h =
         Cpu86.set_reg16 cpu 0 h;
         Cpu86.set_reg16 cpu 1 (ext_action_code action);
         ok t
       in
       let create action =
         match free_handle t with
         | None -> fail t too_many_open_files
         | Some h -> create_file t h name; opened action h
       in
       (match Hashtbl.find_opt t.host_files name, if_exists, if_absent with
        | Some _, Exists_fail, _ -> fail t error_file_exists
        | Some data, Exists_open, _ ->
          (match free_handle t with
           | Some h ->
             ignore (open_file t h name data ~access:Read_write ~inheritable:true);
             opened Opened h
           | None -> fail t too_many_open_files)
        | Some _, Exists_replace, _ -> create Replaced
        | None, _, Absent_fail ->
          fail t (if dir_exists t p then access_denied else file_not_found)
        | None, _, Absent_create ->
          if dir_exists t p then fail t access_denied else create Created))

(* GETSET.ASM $CHAR_OPER 의 AL *)
type char_oper = Get_switch_char | Set_switch_char | Get_availdev | Set_availdev

let char_oper_of_al = function
  | 0 -> Some Get_switch_char
  | 1 -> Some Set_switch_char
  | 2 -> Some Get_availdev
  | 3 -> Some Set_availdev
  | _ -> None

(* 0..3 은 AL·DH 를 그대로 두고, 그 밖은 AL=FFh. \DEV\ 생략 여부는 늘
   FFh(생략 가능)이고 바꾸기는 받기만 한다. CF 는 어느 쪽이든 그대로다. *)
let char_oper t =
  let cpu = t.cpu in
  match char_oper_of_al (Cpu86.reg8 cpu 0) with
  | Some Get_switch_char -> Cpu86.set_reg8 cpu 2 (rd8 t (sda pre_swap_switch_char))
  | Some Set_switch_char -> wr8 t (sda pre_swap_switch_char) (Cpu86.reg8 cpu 2)
  | Some Get_availdev -> Cpu86.set_reg8 cpu 2 byte_max
  | Some Set_availdev -> ()
  | None -> Cpu86.set_reg8 cpu 0 byte_max

let verify_on = 1

(* DISP.ASM $SET_CTRL_C_TRAPPING 의 AL. 06h 는 DOS 5 가 더했다(RBIL
   INT 21/AX=3306h). *)
type break_oper =
  | Get_break | Set_break | Swap_break | Get_cpsw | Set_cpsw | Boot_drive | True_version

let break_oper_of_al = function
  | 0 -> Some Get_break
  | 1 -> Some Set_break
  | 2 -> Some Swap_break
  | 3 -> Some Get_cpsw
  | 4 -> Some Set_cpsw
  | 5 -> Some Boot_drive
  | 6 -> Some True_version
  | _ -> None

let break_on = 1
(* MSCONST.ASM BOOTDRIVE 는 1 이 A: 다. 이 기계의 드라이브는 C: 하나다. *)
let boot_drive = default_drive + 1
(* 3306h DL·DH: 개정 번호 없는 5.00, ROM(비트 3)에도 HMA(비트 4)에도
   없다 — XMS 가 HMA 를 없다고 답한다(Dos_xms Hma_missing). 30h AL=01h 의
   BH(비트 3: ROM)도 이 깃발이다. *)
let dos_revision = 0
let dos_version_flags = 0

(* 깃발은 SWAP_START 의 CNTCFLAG 다. 01h 는 DL 을 그대로 두고(PUSH DX),
   02h 는 DL 과 맞바꾼다. 03h·04h 는 CPSW 코드가 주석 처리돼 아무것도
   안 한다. 06h 는 AL 을 그대로 둔다. 그 밖은 AL=FFh. 어느 갈래도 IRET
   으로 끝나 CF 는 그대로다. Ctrl-C 검사 자체는 이 기계에 없어 깃발은
   읽고 쓰기만 한다. *)
let break_oper t =
  let cpu = t.cpu in
  let flag = sda sda_cntc_flag in
  match break_oper_of_al (Cpu86.reg8 cpu 0) with
  | Some Get_break -> Cpu86.set_reg8 cpu 2 (rd8 t flag)
  | Some Set_break -> wr8 t flag (Cpu86.reg8 cpu 2 land break_on)
  | Some Swap_break ->
    let old = rd8 t flag in
    wr8 t flag (Cpu86.reg8 cpu 2 land break_on);
    Cpu86.set_reg8 cpu 2 old
  | Some Get_cpsw | Some Set_cpsw -> ()
  | Some Boot_drive -> Cpu86.set_reg8 cpu 2 boot_drive
  | Some True_version ->
    Cpu86.set_reg8 cpu 3 dos_version_major;        (* BL *)
    Cpu86.set_reg8 cpu 7 dos_version_minor;        (* BH *)
    Cpu86.set_reg8 cpu 2 dos_revision;             (* DL *)
    Cpu86.set_reg8 cpu 6 dos_version_flags         (* DH *)
  | None -> Cpu86.set_reg8 cpu 0 byte_max

(* GETSET.ASM $GET_VERSION: AL.AH = 버전, BH = OEMNUM, BL:CX = USERNUM.
   DOSMES.ASM 의 MS 판 OEMNUM 은 FFh 이고, USERNUM 은 초기값이 없어(?)
   0 으로 둔다. DOS 5 부터 AL=01h 면 BH 는 OEM 번호 대신 버전 깃발이다
   (RBIL INT 21/AH=30h). RBIL 은 AL 00h·01h 만 적어서 다른 AL 은 DOS 5
   전처럼 OEM 번호를 준다. return 으로 끝나 CF 는 그대로다. *)
let oem_microsoft = 0xFF
let user_number = 0                    (* 24 비트 *)
let version_flag_request = 1

let get_version t =
  let cpu = t.cpu in
  let bh =
    if Cpu86.reg8 cpu 0 = version_flag_request then dos_version_flags else oem_microsoft
  in
  Cpu86.set_reg8 cpu 0 dos_version_major;
  Cpu86.set_reg8 cpu 4 dos_version_minor;
  Cpu86.set_reg16 cpu 3 ((bh lsl 8) lor (user_number lsr 16));      (* BH, BL *)
  Cpu86.set_reg16 cpu 1 (user_number land 0xffff)                   (* CX *)

(* ALLOC.ASM $AllocOper 의 AL *)
type alloc_oper = Get_strategy | Set_strategy

let alloc_oper_of_al = function
  | 0 -> Some Get_strategy
  | 1 -> Some Set_strategy
  | _ -> None

(* AL=0 은 AX=AllocMethod(AH=0), AL=1 은 AllocMethod=BL 이고 AX 는 그대로.
   둘 다 SYS_RET_OK 라 CF=0. 그 밖은 locus 를 Mem 으로 두고 에러 1. *)
let alloc_oper t =
  let cpu = t.cpu in
  match alloc_oper_of_al (Cpu86.reg8 cpu 0) with
  | Some Get_strategy -> Cpu86.set_reg16 cpu 0 (rd8 t (sda pre_swap_alloc_method)); ok t
  | Some Set_strategy -> wr8 t (sda pre_swap_alloc_method) (Cpu86.reg8 cpu 3); ok t
  | None -> set_locus t Dos_error.Memory; fail t invalid_function

(* MS-DOS 4.0 의 마지막 기능 번호(MS_TABLE.ASM MAXCOM, $Extended_Open).
   그 위는 DISP.ASM BADCALL 이 AL=0 만 쓰고 IRET 한다. 다른 레지스터와
   CF 는 그대로다 — 소스 주석: CF 를 세우면 프로그램이 깨질 수 있다.
   AX=71A0h(긴 파일 이름 지원?)를 부르고 AX=7100h 를 보고 「없음」을 아는
   프로그램이 이 값을 읽는다. *)
let max_function = 0x6C

(* 표 안([max_function] 이하)의 기능 중 이 DOS 가 아직 만들지 않은
   것은 CPU 에 없는 명령처럼 [Cpu86.Unsupported] 로 멈춘다. 레지스터를 그대로 둔 채 돌아가면 호출자는 성공으로 읽는다
   (#61). INT 21h 는 어느 길로 들어와도 2 바이트 [CD xx] 를 지나 이리
   온다(호출자의 INT, 또는 훅이 옛 벡터로 넘긴 ROM 스텁의 INT). IP 를
   그 INT 로 되돌려, 다시 돌려도 지나가지 않고 같은 자리에서 멈춘다. *)
let int_instruction_length = 2

let unsupported_function t ah =
  let cpu = t.cpu in
  let at = (Cpu86.dump_ip cpu - int_instruction_length) land 0xffff in
  Cpu86.set_ip cpu at;
  raise
    (Cpu86.Unsupported
       (Printf.sprintf "INT 21h AH=%02Xh AL=%02Xh @%04x:%04x" ah (Cpu86.reg8 cpu 0)
          (Cpu86.seg cpu 1) at))

let service_immediate t =
  let cpu = t.cpu in
  let ah = Cpu86.reg8 cpu 4 in
  match ah with
  | 0x4D ->
    (* 마지막 자식의 종료 코드 — AH 는 종료 사유, 정상 종료는 0 *)
    Cpu86.set_reg8 cpu 0 t.last_child_code;
    Cpu86.set_reg8 cpu 4 0;
    ok t
  | 0x02 -> stdout_put t (Cpu86.reg8 cpu 2)
  | 0x06 ->
    (* 직접 콘솔 입출력. DL=FF 면 읽기(ZF 로 있고없음), 아니면 쓰기.
       Turbo Pascal 런타임의 에러 메시지가 이 길로 나온다 — 없으면
       화면에 아무 흔적 없이 죽는다(실측: "Runtime error 006"). *)
    let dl = Cpu86.reg8 cpu 2 in
    if dl = 0xFF then
      (match ext_read t with
       | Some c ->
         Cpu86.set_reg8 cpu 0 c;
         Cpu86.set_flags cpu (Cpu86.flags cpu land lnot Cpu86.f_zero)
       | None ->
        Cpu86.set_reg8 cpu 0 0;
        Cpu86.set_flags cpu (Cpu86.flags cpu lor Cpu86.f_zero)
      )
    else teletype t dl dos_output_color
  | 0x09 ->
    (* '$' 로 끝나는 문자열. 길이를 안 주는 대신 끝 표시를 찾는다. *)
    let base = seg_off t 3 2 in
    let i = ref 0 and stop = ref false in
    while (not !stop) && !i < 65536 do
      let c = rd8 t (base + !i) in
      if c = Char.code '$' then stop := true
      else begin stdout_put t c; incr i end
    done
  | 0x0B -> Cpu86.set_reg8 cpu 0 (if console_ready t then 0xFF else 0x00)
  | 0x0D -> ()                              (* 디스크 리셋 *)
  | 0x0E -> Cpu86.set_reg8 cpu 0 (default_drive + 1)
  | 0x19 -> Cpu86.set_reg8 cpu 0 default_drive
  | 0x1A -> t.dta <- seg_off t 3 2
  | 0x1B -> allocation_info t ~drive:0
  | 0x1C -> allocation_info t ~drive:(Cpu86.reg8 cpu 2)
  | 0x2F ->
    Cpu86.set_seg cpu 0 ((t.dta lsr 4) land 0xffff);
    Cpu86.set_reg16 cpu 3 (t.dta land 0x0f)
  | 0x25 ->
    let v = Cpu86.reg8 cpu 0 in
    wr16 t (v * 4) (Cpu86.reg16 cpu 2);
    wr16 t ((v * 4) + 2) (Cpu86.seg cpu 3)
  | 0x35 ->
    let v = Cpu86.reg8 cpu 0 in
    Cpu86.set_reg16 cpu 3 (rd16 t (v * 4));
    Cpu86.set_seg cpu 0 (rd16 t ((v * 4) + 2))
  | 0x29 -> parse_fcb_service t
  | 0x2A ->
    ignore (read_clock t : int);
    let d = Dos_clock.date_of_days t.dos_days in
    Cpu86.set_reg16 cpu 1 d.year;
    Cpu86.set_reg8 cpu 6 d.month;
    Cpu86.set_reg8 cpu 2 d.day;
    Cpu86.set_reg8 cpu 0 (Dos_clock.weekday t.dos_days)
  | 0x2B ->
    (match
       Dos_clock.date_of_fields ~year:(Cpu86.reg16 cpu 1) ~month:(Cpu86.reg8 cpu 6)
         ~day:(Cpu86.reg8 cpu 2)
     with
     | None -> Cpu86.set_reg8 cpu 0 bad_clock_value
     | Some d ->
       (* DODATE: 날 수를 정하고, 시각을 읽어 그대로 다시 쓴다. 틱은 시각을
          거쳐 돌아오며 한 틱 줄 수 있다. *)
       let time = Dos_clock.time_of_ticks (read_clock t) in
       write_clock t ~days:(Dos_clock.days_of_date d) ~ticks:(Dos_clock.ticks_of_time time);
       Cpu86.set_reg8 cpu 0 0)
  | 0x2C ->
    let time = Dos_clock.time_of_ticks (read_clock t) in
    Cpu86.set_reg8 cpu 5 time.hour;
    Cpu86.set_reg8 cpu 1 time.minute;
    Cpu86.set_reg8 cpu 6 time.second;
    Cpu86.set_reg8 cpu 2 time.hundredths;
    Cpu86.set_reg8 cpu 0 0
  | 0x2D ->
    (match
       Dos_clock.time_of_fields ~hour:(Cpu86.reg8 cpu 5) ~minute:(Cpu86.reg8 cpu 1)
         ~second:(Cpu86.reg8 cpu 6) ~hundredths:(Cpu86.reg8 cpu 2)
     with
     | None -> Cpu86.set_reg8 cpu 0 bad_clock_value
     | Some time ->
       (* $SET_TIME 은 먼저 시계를 읽어 넘긴 자정을 날짜에 반영한다 *)
       ignore (read_clock t : int);
       write_clock t ~days:t.dos_days ~ticks:(Dos_clock.ticks_of_time time);
       Cpu86.set_reg8 cpu 0 0)
  | 0x30 -> get_version t
  | 0x33 -> break_oper t
  | 0x36 ->
    (* 남은 디스크 공간: 섹터/클러스터, 가용 클러스터, 섹터 크기,
       전체 클러스터. AH=40h 가 디스크가 찼는지 볼 때도 같은 값을 쓴다. *)
    Cpu86.set_reg16 cpu 0 sectors_per_cluster;
    Cpu86.set_reg16 cpu 3 free_clusters;
    Cpu86.set_reg16 cpu 1 bytes_per_sector;
    Cpu86.set_reg16 cpu 2 total_clusters
  | 0x38 -> Dos_nls.international t
  | 0x39 ->
    (match guest_file t (seg_off t 3 2) with
     | Error e -> fail t e
     | Ok p ->
       if file_exists t p || dir_exists t p then fail t access_denied
       else begin Hashtbl.replace t.dirs (Dos_path.key p) (); ok t end)
  | 0x3A ->
    (match guest_path t (seg_off t 3 2) with
     | Error e -> fail t e
     | Ok p ->
       if p = Dos_path.root || not (dir_exists t p) then fail t path_not_found
       else if Dos_path.is_within ~dir:p t.cwd then fail t removing_current_directory
       else if not (is_empty_dir t p) then fail t access_denied
       else begin Hashtbl.remove t.dirs (Dos_path.key p); ok t end)
  | 0x3B ->
    (match guest_path t (seg_off t 3 2) with
     | Ok p when dir_exists t p -> t.cwd <- p; ok t
     | Ok _ -> fail t path_not_found
     | Error e -> fail t e)
  (* Both take a free number before they look at the name ($Open and
     $Creat share AccessFile, FILE.ASM). A created file is open for
     reading and writing (CREATE.ASM). *)
  | 0x3C | 0x5B ->
    (match free_handle t with
     | None -> fail t too_many_open_files
     | Some h ->
       (match accessed_file t (seg_off t 3 2) with
        | Error e -> fail t e
        | Ok p when dir_exists t p -> fail t access_denied
        | Ok p ->
          let name = Dos_path.key p in
          if ah = 0x5B && Hashtbl.mem t.host_files name then fail t error_file_exists
          else begin
            create_file t h name;
            Cpu86.set_reg16 cpu 0 h;
            ok t
          end))
  | 0x3D ->
    (match free_handle t, open_mode (Cpu86.reg8 cpu 0) with
     | None, _ -> fail t too_many_open_files
     | Some _, None -> fail t invalid_access
     | Some h, Some (access, inheritable) ->
       (match accessed_file t (seg_off t 3 2) with
        | Error e -> fail t e
        | Ok p ->
          let name = Dos_path.key p in
          (match named_device p, Hashtbl.find_opt t.host_files name with
           | Some dev, _ ->
             Hashtbl.replace t.handles h { target = Device dev; access; inheritable; pos = 0 };
             Cpu86.set_reg16 cpu 0 h;
             ok t
           | None, Some data ->
             ignore (open_file t h name data ~access ~inheritable);
             Cpu86.set_reg16 cpu 0 h;
             ok t
           | None, None -> fail t (if dir_exists t p then access_denied else file_not_found))))
  | 0x3E -> if close_handle t (Cpu86.reg16 cpu 3) then ok t else fail t 6
  (* dup/dup2 는 같은 열린 파일을 가리킨다 — 위치와 내용을 나눠 쓴다.
     사본을 주면 한쪽에 쓴 것이 다른 쪽에 안 보인다. *)
  | 0x45 ->
    (match Hashtbl.find_opt t.handles (Cpu86.reg16 cpu 3) with
     | Some hd ->
       (match free_handle t with
        | Some h ->
          Hashtbl.replace t.handles h hd;
          Cpu86.set_reg16 cpu 0 h;
          ok t
        | None -> fail t too_many_open_files)
     | None -> fail t invalid_handle)
  (* $Dup2 (MS-DOS 4.0 DOS/HANDLE.ASM) closes CX first and ignores how
     that went, then checks CX and BX. So BX = CX closes the handle and
     answers 6, and a bad BX still closes CX. *)
  | 0x46 ->
    let target = Cpu86.reg16 cpu 1 in
    ignore (close_handle t target);
    (match Hashtbl.find_opt t.handles (Cpu86.reg16 cpu 3) with
     | Some hd when target < max_handles -> Hashtbl.replace t.handles target hd; ok t
     | Some _ | None -> fail t invalid_handle)
  | 0x40 ->
    let h = Cpu86.reg16 cpu 3 in
    let n = Cpu86.reg16 cpu 1 in
    let src = seg_off t 3 2 in
    (match Hashtbl.find_opt t.handles h with
     | None -> fail t invalid_handle
     (* DOS_WRITE (DISK.ASM) checks the access mode first, for files and
        devices alike. *)
     | Some { access = Read_only; _ } -> fail t access_denied
     | Some { target = Device Con; _ } ->
       for i = 0 to n - 1 do teletype t (rd8 t (src + i)) dos_output_color done;
       Cpu86.set_reg16 cpu 0 n;
       ok t
     | Some { target = Device ((Aux | Prn) as dev); _ } ->
       unmodelled_transfer t dev ~count:n ~needs:serial_parallel_needs
     | Some { target = Device Emm; _ } ->
       unmodelled_transfer t Emm ~count:n ~needs:emm_needs
     | Some ({ target = File { data; _ }; _ } as hd) ->
       Cpu86.set_reg16 cpu 0 (file_write hd data ~count:n ~byte:(fun i -> bus_rd8 t (src + i)));
       ok t)
  | 0x41 ->
    (match guest_file t (seg_off t 3 2) with
     | Error e -> fail t e
     | Ok p when file_exists t p -> Hashtbl.remove t.host_files (Dos_path.key p); ok t
     | Ok p -> fail t (if dir_exists t p then access_denied else file_not_found))
  | 0x42 ->
    let h = Cpu86.reg16 cpu 3 in
    let off32 = (Cpu86.reg16 cpu 1 lsl 16) lor Cpu86.reg16 cpu 2 in
    (* The handle is checked before the method (CheckOwner, then CMP AL,2). *)
    (match Hashtbl.find_opt t.handles h with
     | None -> fail t invalid_handle
     | Some hd ->
       let size =
         match hd.target with
         | File { data; _ } -> Bytes.length !data
         | Device _ -> device_size
       in
       let origin =
         match Cpu86.reg8 cpu 0 with
         | 0 -> Some 0
         | 1 -> Some hd.pos
         | 2 -> Some size
         | _ -> None
       in
       (match origin with
        | None -> fail t invalid_function
        | Some base ->
          let newpos = (base + off32) land position_mask in
          hd.pos <- newpos;
          Cpu86.set_reg16 cpu 0 (newpos land 0xffff);
          Cpu86.set_reg16 cpu 2 (newpos lsr 16);
          ok t))
  | 0x43 ->
    (match guest_file t (seg_off t 3 2) with
     | Error e -> fail t e
     | Ok p ->
       let attr =
         if file_exists t p then Some attr_archive
         else if dir_exists t p then Some attr_directory
         else None
       in
       (match attr with
        | Some a -> if Cpu86.reg8 cpu 0 = 0 then Cpu86.set_reg16 cpu 1 a; ok t
        | None -> fail t file_not_found))
  | 0x44 -> Dos_ioctl.service t
  | 0x47 ->
    (* DL 0 은 기본 드라이브, 3 은 C:. 앞의 [\] 없이 쓰고, 루트는 빈
       문자열이다. *)
    let dl = Cpu86.reg8 cpu 2 in
    if dl <> 0 && dl <> default_drive + 1 then fail t invalid_drive
    else begin
      let dst = seg_off t 3 6 and cwd = Dos_path.key t.cwd in
      String.iteri (fun i c -> wr8 t (dst + i) (Char.code c)) cwd;
      wr8 t (dst + String.length cwd) 0;
      Cpu86.set_reg16 cpu 0 0x0100;
      ok t
    end
  | 0x48 ->
    (match allocate t (Cpu86.reg16 cpu 3) with
     | Some seg -> Cpu86.set_reg16 cpu 0 seg; ok t
     | None ->
       Cpu86.set_reg16 cpu 3 (largest_free t);
       fail t 8)
  | 0x49 -> if free_block t (Cpu86.seg cpu 0) then ok t else fail t 9
  | 0x4A ->
    (match resize_block t (Cpu86.seg cpu 0) (Cpu86.reg16 cpu 3) with
     | Ok () -> ok t
     | Error 9 -> fail t 9
     | Error avail -> Cpu86.set_reg16 cpu 3 (max 0 avail); fail t 8)
  | 0x4E ->
    (* CX bit4 가 서야 디렉터리도 찾는다. 하위 디렉터리는 [.] 과 [..] 을
       먼저 보인다 — 실기 디렉터리의 첫 두 항목이다. *)
    (match Dos_path.parse_pattern ~cwd:t.cwd (asciiz_at t (seg_off t 3 2)) with
     | Error _ -> t.find_queue <- []; fail t path_not_found
     | Ok (dir, _) when not (dir_exists t dir) -> t.find_queue <- []; fail t path_not_found
     | Ok (dir, pattern) ->
       let dirs_too = Cpu86.reg16 cpu 1 land attr_directory <> 0 in
       let dots =
         if dirs_too && dir <> Dos_path.root then [ (".", Dir_hit "."); ("..", Dir_hit "..") ]
         else []
       in
       let named =
         List.sort (fun (a, _) (b, _) -> compare a b)
           (List.filter
              (fun (_, hit) -> match hit with File_hit _ -> true | Dir_hit _ -> dirs_too)
              (entries_of t dir))
       in
       let hits =
         List.filter_map
           (fun (name, hit) -> if matches_pattern ~pattern ~name then Some hit else None)
           (dots @ named)
       in
       (match hits with
        | [] -> t.find_queue <- []; fail t file_not_found
        | first :: rest -> t.find_queue <- rest; fill_find_block t first; ok t))
  | 0x4F ->
    (match t.find_queue with
     | [] -> fail t no_more_files
     | next :: rest -> t.find_queue <- rest; fill_find_block t next; ok t)
  | 0x56 ->
    (match guest_file t (seg_off t 3 2), guest_file t ((Cpu86.seg cpu 0 lsl 4) + Cpu86.reg16 cpu 7) with
     | Error e, _ | _, Error e -> fail t e
     | Ok src, Ok dst ->
       (match Hashtbl.find_opt t.host_files (Dos_path.key src) with
        | None -> fail t file_not_found
        | Some _ when file_exists t dst || dir_exists t dst -> fail t access_denied
        | Some d ->
          Hashtbl.remove t.host_files (Dos_path.key src);
          Hashtbl.replace t.host_files (Dos_path.key dst) d;
          ok t))
  | 0x57 ->
    if Hashtbl.mem t.handles (Cpu86.reg16 cpu 3) then begin
      if Cpu86.reg8 cpu 0 = 0 then begin
        Cpu86.set_reg16 cpu 1 0;
        Cpu86.set_reg16 cpu 2 0x2821
      end;
      ok t
    end
    else fail t 6
  | 0x59 ->
    (* GETSET.ASM $GetExtendedError: AX=EXTERR, BL=action, BH=class,
       CH=locus(CL 그대로), ES:DI=EXTERRPT, CF=0 *)
    let word off = rd8 t (sda off) lor (rd8 t (sda (off + 1)) lsl 8) in
    Cpu86.set_reg16 cpu 0 (word sda_exterr);
    Cpu86.set_reg16 cpu 3 (word sda_exterr_action);
    Cpu86.set_reg8 cpu 5 (rd8 t (sda sda_exterr_locus));
    Cpu86.set_reg16 cpu 7 (word sda_exterr_pointer);
    Cpu86.set_seg cpu 0 (word (sda_exterr_pointer + 2));
    ok t
  | 0x2E ->
    (* GETSET.ASM $SET_VERIFY_ON_WRITE: AND AL,1 을 VERFLG 에 두고, 그 AL 을
       DISP.ASM LEAVEDOS 가 돌려준다. CF 는 그대로 *)
    let flag = Cpu86.reg8 cpu 0 land verify_on in
    wr8 t (sda pre_swap_verify) flag;
    Cpu86.set_reg8 cpu 0 flag
  | 0x54 -> Cpu86.set_reg8 cpu 0 (rd8 t (sda pre_swap_verify))   (* $GET_VERIFY_ON_WRITE *)
  | 0x37 -> char_oper t
  | 0x58 -> alloc_oper t
  | 0x34 ->
    (* MISC.ASM $GET_INDOS_FLAG: ES:BX = INDOS. AX·CF 는 그대로 *)
    Cpu86.set_seg cpu 0 sda_seg;
    Cpu86.set_reg16 cpu 3 sda_in_dos
  | 0x50 ->
    (* DISP.ASM $SET_CURRENT_PDB: MOV [CurrentPDB],BX 하고 IRET. 다른 레지스터와
       CF 는 그대로다. DTA 도 건드리지 않는다 *)
    t.psp_seg <- Cpu86.reg16 cpu 3
  | 0x55 -> create_child_psp t ~seg:(Cpu86.reg16 cpu 2) ~block_end:(Cpu86.reg16 cpu 6)
  | 0x51 | 0x62 ->
    (* DISP.ASM 은 둘 다 $GET_CURRENT_PDB 로 보낸다: BX 만 쓰고 IRET.
       51h 는 DOS 2 때의 내부 이름 *)
    Cpu86.set_reg16 cpu 3 t.psp_seg
  | 0x63 -> Dos_nls.lead_byte_table t
  | 0x65 -> Dos_nls.extended_country t
  | 0x66 -> Dos_nls.code_page t
  | 0x68 | 0x6A -> ok t                     (* 파일 반영($Commit) — 메모리라 즉시 *)
  | 0x6C -> extended_open t
  | 0x0F -> fcb_open t
  | 0x10 -> fcb_close t
  | 0x14 -> fcb_io t ~dir:Fcb_read ~where:Sequential
  | 0x15 -> fcb_io t ~dir:Fcb_write ~where:Sequential
  | 0x16 -> fcb_create t
  | 0x21 -> fcb_io t ~dir:Fcb_read ~where:Random_record
  | 0x22 -> fcb_io t ~dir:Fcb_write ~where:Random_record
  | 0x27 -> fcb_io t ~dir:Fcb_read ~where:Random_block
  | 0x28 -> fcb_io t ~dir:Fcb_write ~where:Random_block
  | 0x23 -> fcb_file_size t
  | 0x24 -> fcb_set_random t
  | 0x11 -> fcb_find_first t
  | 0x12 -> fcb_find_next t
  | 0x13 -> fcb_delete t
  | 0x17 -> fcb_rename t
  | 0x18 | 0x1D | 0x1E | 0x20 | 0x61 ->
    (* MS_TABLE.ASM 의 빈 칸 CPMFunc: XOR AL,AL 뒤 LEAVEDOS *)
    Cpu86.set_reg8 cpu 0 0
  | ah when ah > max_function -> Cpu86.set_reg8 cpu 0 0
  | _ ->
    (* 집계에 올린 뒤 멈춘다. dosboot 는 멈춤을 찍고 집계도 찍는다. *)
    report_unserved t No_function ~vector:0x21;
    unsupported_function t ah

let terminate t = child_exit t ~code:0 ~keep:None

(* AH=3Fh. CON waits for a line; a file answers at once. DOS_READ
   (DISK.ASM) checks the access mode before the count, so even 0 bytes
   from a write-only open, PRN included, is error 5. *)
let read_handle t =
  let cpu = t.cpu in
  let destination = seg_off t 3 2 and length = Cpu86.reg16 cpu 1 in
  match Hashtbl.find_opt t.handles (Cpu86.reg16 cpu 3) with
  | None -> fail t invalid_handle; Completed
  | Some { target = Device Con; _ } ->
    if length = 0 || t.console_pending <> "" then return_console_bytes t ~destination ~length
    else resume_input t (Read_console_line { destination; length; line = { text = ""; echo_widths = [] } })
  | Some { access = Write_only; _ } -> fail t access_denied; Completed
  | Some { target = Device ((Aux | Prn) as dev); _ } ->
    unmodelled_transfer t dev ~count:length ~needs:serial_parallel_needs;
    Completed
  | Some { target = Device Emm; _ } ->
    unmodelled_transfer t Emm ~count:length ~needs:emm_needs;
    Completed
  | Some ({ target = File { data; _ }; _ } as hd) ->
    let take = min length (max 0 (Bytes.length !data - hd.pos)) in
    blit_to_mem t !data hd.pos destination take;
    hd.pos <- hd.pos + take;
    Cpu86.set_reg16 cpu 0 take;
    ok t;
    Completed

(* DOS 가 INT 0 에 거는 처리. MS-DOS 2.0 CTRLC.ASM 의 DIVOV 는 콘솔에
   DOSMES.ASM 의 DIVMES(CR LF "Divide overflow" CR LF)를 쓰고, Ctrl-C 로
   끊을 때와 같이 AX=4C00h 로 프로그램을 끝낸다. 종료 코드는 0 이다. DOS
   는 이 종료의 사유를 Ctrl-C(AH=4Dh 의 AH=1)로 남기지만 이 기계는 사유를
   따로 두지 않아 0 으로 답한다. *)
let divide_overflow_message = "\r\nDivide overflow\r\n"

let divide_overflow t =
  String.iter (fun c -> put_char t (Char.code c) 0x07) divide_overflow_message;
  child_exit t ~code:0 ~keep:None

let rec service t ~return_to =
  enter_call t;
  match Cpu86.reg8 t.cpu 4 with
  | (0x01 | 0x07 | 0x08) as ah -> resume_input t (Read_character { echo = ah = 0x01 })
  | 0x0A ->
    let base = seg_off t 3 2 in
    let capacity = rd8 t base in
    if capacity = 0 then Completed
    else resume_input t (Read_buffered_line { base; capacity; line = { text = ""; echo_widths = [] } })
  | 0x0C ->
    let sub_fn = Cpu86.reg8 t.cpu 0 in
    while key_pending t do ignore (pop_key t) done;
    t.ext_scan_pending <- 0;
    (match sub_fn with
     | 0x01 | 0x06 | 0x07 | 0x08 | 0x0A ->
       Cpu86.set_reg8 t.cpu 4 sub_fn;
       service t ~return_to
     | _ -> Cpu86.set_reg8 t.cpu 0 0; Completed)
  | 0x3F -> read_handle t
  | 0x4B -> exec_program t ~return_to
  | 0x00 -> terminate t; Control_transferred
  | 0x4C -> child_exit t ~code:(Cpu86.reg8 t.cpu 0) ~keep:None; Control_transferred
  | 0x31 ->
    child_exit t ~code:(Cpu86.reg8 t.cpu 0) ~keep:(Some (Cpu86.reg16 t.cpu 2));
    Control_transferred
  | _ -> service_immediate t; Completed
