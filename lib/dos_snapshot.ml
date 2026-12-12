(* Whole-machine snapshot. See dos_snapshot.mli. *)

open Dos_state
module C = Dos_snap_codec

let magic = "OCAML-DOS-SNAPSHOT\000"

(* Bump by hand whenever what [save] writes changes shape or meaning for a
   machine that could already be built. A new device that shows as a new
   value of a tag byte, or as a record after the payload's end, does not
   bump it: every machine that could be built before is written the same
   way, so its older snapshots read the same (RFC 0008). The Sound
   Blaster's byte after the DMA controller is such a tag: 0 no card, 1 SB
   2.0, the bytes format 45's "card present" bool wrote.
   A snapshot of any other version is refused; nothing reads an old one.
   2: no next-handle counters (DOS and EMS handles reuse the lowest free
   number), and every int is range-checked on write as well as read.
   3: a handle's [data] is a pool index into a separate buffer pool
   (#35), not inline bytes -- two handles opened separately on one name
   now share a buffer, and the pool keeps that sharing across a
   save/restore round trip the way it already kept [dup]'s whole-record
   sharing.
   4: the mouse carries its INT 33h AX=0x0C registration (mask, segment,
   offset) after dx/dy, so a restored machine keeps calling the handler
   the guest registered. Snapshots of format 3 are refused; only the
   current format is read.
   5: suspended BIOS input services carry their return boundary, and both
   input and EXEC carry their owned ROM service return frame.
   6: DOS byte/line continuations, partial echo widths, and remaining cooked
   console bytes are carried explicitly.
   7: the mouse carries each button's press and release log (INT 33h
   AX=05h/06h) and the AX=07h/08h ranges.
   8: the mouse carries its cursor flag (an int, not a visible bool) and
   the AX=09h graphics and AX=0Ah text cursor shapes.
   9: the mouse ranges are always set (the driver fits them to the virtual
   screen of the video mode), so each is two words with no flag.
   10: after its motion counters the mouse carries the AX=0Fh mickey
   ratios, the AX=1Ah speeds, the double-speed threshold and the eighths of
   a mickey left over from the last move.
   11: the ports carry PIT channel 2 (mode, access, latch, count register
   and the counting segment) right after the cycle counter.
   12: the payload opens with the CPU model, and an 80386 carries the upper
   halves of its eight registers and FS, GS after the cycle count.
   13: whether an MPU-401 is in the machine, and its mode and waiting
   answers, after the OPL2 timers.
   14: each OPL2 timer carries its next overflow (or stopped) and a flag
   that is clear, raised or masked, in place of a one-shot expiry stamp.
   15: the ports carry the CPU speed (cycles per PIT tick) first, so a
   restored machine keeps the clock it was saved with.
   16: EMS carries the OS handle 0 among its handles, a frame page is shown
   or empty instead of handle 0 standing for empty, and each handle's page
   map saved by INT 67h AH=47h.
   17: the interrupt controller (mask, requests, in service, OCW3 read
   choice) and the keyboard controller (queued bytes, port 0x60, its full
   flag, the last read) replace the PIC mask, the last scan code and the
   machine's pending-tick flag.
   18: the CRTC registers move from the ports to the video adapter, and
   mode 13h's screen lives in the four planes instead of RAM at 0xA0000.
   19: EMS handle names (INT 67h AH=53h).
   20: text modes load their CRTC table and the text screen follows the
   CRTC start address and offset. A format 19 machine in a text mode holds
   zero CRTC registers, which would now draw every row from row 0.
   21: the keyboard controller also carries the replies it has not sent,
   the command byte, the output port, a command waiting for its byte,
   scanning, the LEDs and the scan code set.
   22: PIT channel 0 is a counter of the same kind as channel 2, written
   right after it with the cycle of its next output rise (IRQ0); the
   machine no longer carries the cycle of its last IRQ0.
   23: the DMA controller (per channel: base and current address and count,
   page, mask, TC, mode; the byte pointer flip-flop) follows the PIC.
   24: the XMS driver's blocks (place, size, lock count, bytes) follow the
   clock, before EMS.
   25: a PIT counter writes its control word bits 5-0 as written (in place
   of mode, access and BCD), the tick its count reaches the counting
   element, and a status byte latched by the read-back command.
   26: whether a Sound Blaster is in the machine, and its DSP (reset,
   answers, the command half written, the playing block, timers, the
   IRQ line, rate, block length, speaker, test register), after the DMA
   controller.
   27: each DSP block, and the block queued behind it, carry their format
   (8-bit PCM or one of three ADPCM sizes), and the DSP carries whether it
   is in MIDI UART mode.
   28: the CMOS carries register A's rate bits and register B after its
   index (Dos_cmos).
   29: directories — the table of directories and the current one after the
   host files, and each find result says whether it is a file (by path key)
   or a directory entry (by name). Host file keys are read back only in
   their canonical Dos_path form.
   30: the CMOS carries the periodic flag raised before its last register A
   write and the cycle its count starts from, after register B.
   31: the slave 8259 (mask, requests, in service, OCW3 read choice) after
   the master's.
   32: the CMOS carries whether its IRQ8 line is up and the cycle IRQF next
   rises, after the periodic count start.
   33: a suspended service may wait for INT 15h AH=86h (input request tag
   4, no fields).
   34: the OPL2's voice registers 00h-F5h after its timers (Dos_opl).
   35: the mouse driver's drawn cursor after the mouse ranges: none, a text
   cell (page, column, row, the word under it) or a graphics block (left,
   top, width, height, the points under it).
   36: DOS keeps its own day count (MS-DOS DAYCNT) after the clock fields;
   the DOS time of day is the BIOS tick count in RAM.
   37: the standard devices are handle records too: a record is a file
   (name, buffer) or CON, AUX or PRN, then its position.
   38: a handle record carries its access mode and whether EXEC's child
   gets it, between the target and the position.
   39: port 3D9h's value lives only in the video state; the ports no
   longer carry a copy.
   40: the video state's picture kind follows graphics controller
   register 5 bit 6; 13h loads that register as 40h.
   41: a handle record may name the EMM device (target tag 4).
   42: the ports no longer carry the port 3DAh bit 0 toggle; bit 0 follows
   the frame time.
   43: a 386 machine has 16 MB of RAM, so its RAM is that long, its ports carry
   the A20 gate (one bool) right after the keyboard controller, and its XMS
   blocks write no bytes (they are views of the RAM). The payload of an 8086,
   186 or 286 machine has the same bytes as format 42; only the header's
   number differs.
   44: a 386 machine's CPU section, after GS, carries CR0, CR2, CR3, the GDTR
   and IDTR (base, then limit), DR0-DR7 and TR6, TR7: 17 ints and two array
   lengths, 19 eight-byte words, 152 bytes in all. The payload of an 8086, 186 or 286 machine has
   the same bytes as format 43; only the header's number differs.
   45: protected mode. A 386 machine's CPU section, after TR7, carries the six
   segment bases and limits (an array each), CS.D and SS.B (one byte each),
   then LDTR and TR (selector, base, limit): 20 eight-byte words and two bytes,
   162 bytes in all. The instruction pointer is 33 bits wide, so a 386 in
   32-bit code saves its EIP. The payload of an 8086, 186 or 286 machine has
   the same bytes as format 44; only the header's number differs.
   Format 45 also takes device records after the mouse (RFC 0008): a tag
   byte, then the device's state, tags rising, none for a device the
   machine lacks. Tag 1 is the Tandy sound chip, tag 2 the parallel-port
   DAC, tag 3 the GUS, tag 4 the MIDI settings. A machine without them
   writes the bytes it wrote before. *)
let format_version = 45

let digest_hex_len = 32
let checksum_len = 16
let version_len = 8
let header_len = String.length magic + version_len + digest_hex_len + checksum_len

type header = { format : int; core : string }

type error =
  | Not_a_snapshot
  | Wrong_format of { saved : int; supported : int }
  | Corrupt of string

let error_to_string = function
  | Not_a_snapshot -> "not an ocaml-dos snapshot"
  | Wrong_format { saved; supported } ->
    Printf.sprintf "snapshot format %d; this core reads only format %d" saved supported
  | Corrupt message -> "corrupt snapshot: " ^ message

type save_error = Unsaveable of string

let save_error_to_string (Unsaveable message) = "machine cannot be saved: " ^ message

(* ---------- ranges ----------

   Each int field has one range, named by the writer and the reader alike,
   so [save] refuses exactly the values [restore] would. *)

let reg = C.word
let dword = C.range 0 0xffffffff
let instruction_pointer = C.range 0 0x1ffffffff  (* EIP, and 10000h past a 64KB code segment *)
let segment_limit = C.range Cpu86.no_limit 0xffffffff
let handle_number = C.range 0 (max_handles - 1)
let ems_handle_key = C.range Dos_ems.os_handle Dos_ems.max_handle
let cursor_flag = C.range min_int 0
(* 0 = 기본 화살표·소프트웨어 텍스트 커서, 1 = 사용자 비트맵·하드웨어 *)
let cursor_kind = C.range 0 1
let drawn_kind = C.range 0 2
let drawn_side = C.range 1 cursor_rows
let mouse_ratio = C.range 1 0xFFFF  (* 0Fh·13h·1Ah 는 0 을 두지 않는다 *)
let mouse_speed = C.range lowest_speed highest_speed
let mouse_carry = C.range 0 (pixels_per_ratio - 1)
let file_pos = C.count
let vector = C.byte

(* ---------- consistency ----------

   What a range cannot say because it relates two fields. [save] checks it
   before writing and [restore] after reading, so both refuse the same
   machines, and a crafted snapshot is refused at restore instead of
   raising later inside [step] (a mapped page that does not exist, a page
   the EMS blit cannot copy). A DOS handle's position may lie past the end
   of its file: AH=42h can seek there and AH=40h then fills the gap. *)
let sb16_with_tandy t =
  match Option.map Dos_sb.model (Dos_ports.sound_blaster t.ports), Dos_ports.tandy_sound t.ports with
  | Some Dos_sb.Sb16, Some _ -> true
  | Some (Dos_sb.Sb2 | Dos_sb.Sb_pro2 | Dos_sb.Sb16), (Some _ | None) | None, (Some _ | None) -> false

let check_consistency t =
  let page_ok p = let n = Bytes.length p in n = 0 || n = Dos_ems.page_bytes in
  let bad_page =
    Hashtbl.fold (fun h pages acc ->
        if acc = None && not (Array.for_all page_ok pages) then Some h else acc)
      t.ems_pages None
  in
  let shown_ok = function
    | None -> true
    | Some (h, p) ->
      (match Hashtbl.find_opt t.ems_pages h with
       | Some pages -> p < Array.length pages
       | None -> false)
  in
  let saved_ok h m =
    Hashtbl.mem t.ems_pages h
    && Array.length m = Dos_ems.frame_pages
    && Array.for_all shown_ok m
  in
  let return_ok = function
    | Direct_return -> true
    | Interrupt_return { status_mask; _ } ->
      status_mask land lnot (Cpu86.f_carry lor Cpu86.f_zero) = 0
  in
  let input_ok wait =
    let line_ok capacity line =
      String.length line.text < capacity
      && List.length line.echo_widths = String.length line.text
      && List.for_all (fun width -> width >= 1 && width <= 8) line.echo_widths
    in
    let request_ok = match wait.request with
      | Bios_key | Bios_wait | Dos_input (Read_character _) -> true
      | Dos_input (Read_buffered_line { capacity; line; _ }) -> line_ok capacity line
      | Dos_input (Read_console_line { line; _ }) -> line_ok console_line_capacity line
    in
    wait.return_control_flags land lnot (Cpu86.f_interrupt lor Cpu86.f_trap) = 0
    && return_ok wait.service_return
    && request_ok
  in
  match bad_page with
  | Some h -> Error (Printf.sprintf "EMS handle %d has a page that is not 0 or %d bytes" h
                       Dos_ems.page_bytes)
  | None ->
    if not (Hashtbl.mem t.ems_pages Dos_ems.os_handle) then Error "the EMS OS handle is missing"
    else if Array.length t.ems_mapped <> Dos_ems.frame_pages then Error "EMS frame size differs"
    else if not (Array.for_all shown_ok t.ems_mapped) then
      Error "an EMS frame page maps a page that does not exist"
    else if not (Hashtbl.fold (fun h m acc -> acc && saved_ok h m) t.ems_saved true) then
      Error "an EMS saved page map names a handle or page that does not exist"
    else if not (Dos_ems.names_ok t) then
      Error "an EMS handle name is not one INT 67h AH=53h could have given"
    else if not (List.for_all input_ok t.input_continuations) then
      Error "an input continuation has inconsistent state"
    else if not (List.for_all (fun frame -> return_ok frame.parent_service_return) t.exec_frames) then
      Error "an EXEC return has an invalid flag mask"
    else if String.length t.console_pending > console_line_capacity + 1 then
      Error "pending console bytes exceed the cooked line buffer"
    else if sb16_with_tandy t then
      Error "the Tandy chip and an SB16 both hold port C0h"
    else if not (Dos_ports.pulled_in_time t.ports ~cycle:(Cpu86.cycles t.cpu)) then
      Error "a sound device has counted past the machine's time"
    else Ok ()

(* ---------- device records ---------- *)

(* A device with no place in the payload follows the mouse as a record: a
   tag byte, then its state (RFC 0008). Records come in rising tag order,
   none for a device the machine lacks, so a machine without them writes
   the bytes it wrote before. A tag this core does not know, one seen
   twice or one out of order is refused. Tag 4 is the MIDI settings
   (RFC 0009 「스냅숏」). *)
type device = Tandy_sound | Lpt_dac | Gus | Midi

let device_code = function Tandy_sound -> 1 | Lpt_dac -> 2 | Gus -> 3 | Midi -> 4

let device_of_code = function
  | 1 -> Some Tandy_sound
  | 2 -> Some Lpt_dac
  | 3 -> Some Gus
  | 4 -> Some Midi
  | _ -> None

let write_device_records w t =
  let record device write = C.put_u8 w ~what:"device record" C.byte (device_code device); write () in
  Option.iter (fun chip -> record Tandy_sound (fun () -> Dos_sn76496.write_state w chip))
    (Dos_ports.tandy_sound t.ports);
  Option.iter (fun dac -> record Lpt_dac (fun () -> Dos_lpt_dac.write_state w dac))
    (Dos_ports.lpt_dac t.ports);
  Option.iter (fun g -> record Gus (fun () -> Dos_gus.write_state w g)) (Dos_ports.gus t.ports);
  Option.iter (fun s -> record Midi (fun () -> Midi_settings.save (C.midi_sink w) s))
    (Dos_ports.midi_settings t.ports)

let read_device_records r t =
  let rec next last =
    if C.remaining r > 0 then begin
      let code = C.get_u8 r ~what:"device record" C.byte in
      (match device_of_code code with
       | None -> C.fail "unknown device record"
       | Some _ when code <= last -> C.fail "a device record repeated or out of order"
       | Some Tandy_sound ->
         let chip = Dos_sn76496.create () in
         Dos_sn76496.read_state r chip;
         Dos_ports.plug_tandy_sound t.ports (Some chip)
       | Some Lpt_dac -> Dos_ports.plug_lpt_dac t.ports (Some (Dos_lpt_dac.read_state r))
       | Some Gus -> Dos_ports.plug_gus t.ports (Some (Dos_gus.read_state r))
       | Some Midi -> Dos_ports.plug_midi t.ports (Some (Midi_settings.load (C.midi_source r))));
      next code
    end
  in
  next 0

(* ---------- writing ---------- *)

let sorted_bindings tbl =
  List.sort (fun (a, _) (b, _) -> compare a b)
    (Hashtbl.fold (fun k v acc -> (k, v) :: acc) tbl [])

let put_list w ~what put l =
  C.put w ~what:(what ^ " count") C.count (List.length l);
  List.iter put l

let put_pairs w ~what ~a ~b l =
  put_list w ~what (fun (x, y) -> C.put w ~what a x; C.put w ~what b y) l

(* An EMS frame page: shown (handle, logical page) or empty. *)
let put_shown w = function
  | None -> C.put_bool w false
  | Some (h, p) ->
    C.put_bool w true;
    C.put w ~what:"EMS mapping" ems_handle_key h;
    C.put w ~what:"EMS mapping" C.word p

let put_service_return w = function
  | Direct_return -> C.put_bool w false
  | Interrupt_return { frame_ss; frame_sp; status_mask } ->
    C.put_bool w true;
    List.iter (C.put w ~what:"service return frame" C.word) [frame_ss; frame_sp; status_mask]

let put_line_input w { text; echo_widths } =
  C.put_string w text;
  put_list w ~what:"input echo widths"
    (C.put w ~what:"input echo width" (C.range 1 8)) echo_widths

(* 0 BIOS 키, 1-3 DOS 입력, 4 INT 15h AH=86h 기다리기 *)
let input_request_tags = C.range 0 4

let put_input_request w request =
  let tag n = C.put w ~what:"input request" input_request_tags n in
  match request with
  | Bios_key -> tag 0
  | Bios_wait -> tag 4
  | Dos_input (Read_character { echo }) -> tag 1; C.put_bool w echo
  | Dos_input (Read_buffered_line { base; capacity; line }) ->
    tag 2;
    C.put w ~what:"input buffer address" C.physical base;
    C.put w ~what:"input buffer capacity" (C.range 1 255) capacity;
    put_line_input w line
  | Dos_input (Read_console_line { destination; length; line }) ->
    tag 3;
    C.put w ~what:"input buffer address" C.physical destination;
    C.put w ~what:"console read length" (C.range 1 65535) length;
    put_line_input w line

let put_input_continuation w wait =
  let { request; return_cs; return_ip; return_ss; return_sp;
        return_control_flags; service_return } = wait in
  put_input_request w request;
  List.iter (C.put w ~what:"input return boundary" C.word)
    [return_cs; return_ip; return_ss; return_sp];
  C.put w ~what:"input return control flags" C.word return_control_flags;
  put_service_return w service_return

(* Handle records are shared two ways. Dup (AH=45h/46h) files one whole
   record under two numbers, position included, and an EXEC frame keeps
   the parent's records dormant while a child runs -- either way, a read
   or write through any of those numbers moves the one record. Two names
   opened separately (AH=3Dh twice, Dos_dos.open_file) instead share
   only the underlying bytes: each keeps its own position, but a write
   through one is a read through the other because [handle.data] is the
   same [Bytes.t ref].

   The snapshot keeps both. Handle records pool by physical identity of
   the record, as before. Inside that, buffers pool separately by
   physical identity of the [Bytes.t ref] a record's [data] names, so two
   records that shared a buffer before saving still share the one
   restored ref, not two copies of the same bytes. Pool order is first
   appearance in the sorted live table, then in the frames, so the bytes
   are deterministic. *)
type saved_target =
  | Saved_file of string * int        (* name, buffer pool index *)
  | Saved_device of standard_device

let handle_pool t =
  let buffers = ref [] and buffer_count = ref 0 in
  let buffer_index buf =
    match List.find_opt (fun (b, _) -> b == buf) !buffers with
    | Some (_, i) -> i
    | None ->
      let i = !buffer_count in
      buffers := (buf, i) :: !buffers;
      incr buffer_count;
      i
  in
  let pool = ref [] and count = ref 0 in
  let index h =
    match List.find_opt (fun (x, _) -> x == h) !pool with
    | Some (_, i) -> i
    | None ->
      let i = !count in
      pool := (h, i) :: !pool;
      incr count;
      i
  in
  let live = List.map (fun (n, h) -> (n, index h)) (sorted_bindings t.handles) in
  let frames =
    List.map (fun f -> List.map (fun (n, h) -> (n, index h)) f.parent_handles)
      t.exec_frames
  in
  let saved h =
    let target =
      match h.target with
      | File { hname; data } -> Saved_file (hname, buffer_index data)
      | Device d -> Saved_device d
    in
    (target, h.access, h.inheritable, h.pos)
  in
  let handles = List.map saved (List.rev_map fst !pool) in
  (handles, List.rev_map fst !buffers, live, frames)

let put_buffer w buf = C.put_bytes w !buf

let target_tag = C.range 0 4

let access_tag = C.range 0 2

let put_handle w (target, access, inheritable, pos) =
  let tag = C.put w ~what:"handle target" target_tag in
  (match target with
   | Saved_file (hname, buffer_idx) ->
     tag 0; C.put_string w hname; C.put w ~what:"handle buffer" C.count buffer_idx
   | Saved_device Con -> tag 1
   | Saved_device Aux -> tag 2
   | Saved_device Prn -> tag 3
   | Saved_device Emm -> tag 4);
  C.put w ~what:"handle access" access_tag
    (match access with Read_only -> 0 | Write_only -> 1 | Read_write -> 2);
  C.put_bool w inheritable;
  C.put w ~what:"handle position" file_pos pos

let put_frame w f handles =
  let { parent; parent_service_return; parent_psp; parent_dta; parent_free_base; parent_free_top;
        parent_blocks; parent_handles = _ (* as pool indexes: [handles] *) } = f
  in
  let { snap_regs; snap_segs; snap_ip; snap_flags } = parent in
  C.put_int_array w ~what:"frame registers" reg snap_regs;
  C.put_int_array w ~what:"frame segments" reg snap_segs;
  C.put w ~what:"frame ip" reg snap_ip;
  C.put w ~what:"frame flags" reg snap_flags;
  put_service_return w parent_service_return;
  C.put w ~what:"parent psp" C.word parent_psp;
  C.put w ~what:"parent dta" C.physical parent_dta;
  C.put w ~what:"parent free base" C.word parent_free_base;
  C.put w ~what:"parent free top" C.word parent_free_top;
  put_pairs w ~what:"parent block" ~a:C.word ~b:C.word parent_blocks;
  put_pairs w ~what:"parent handle" ~a:handle_number ~b:C.count handles

(* The CPU model as one byte, the first of the payload: [read_payload] builds
   the machine from it before reading anything else. *)
let model_code = function
  | Cpu86.I8086 -> 0
  | Cpu86.I80186 -> 1
  | Cpu86.I80286 -> 2
  | Cpu86.I80386 -> 3

let model_of_code = function
  | 0 -> Some Cpu86.I8086
  | 1 -> Some Cpu86.I80186
  | 2 -> Some Cpu86.I80286
  | 3 -> Some Cpu86.I80386
  | _ -> None

(* Every [Dos_state.t] field is named: a field added to the machine fails the
   build here until the snapshot carries it or says why not. [read_payload]
   reads in exactly this order with the same ranges. *)
let write_payload w t =
  let { mem; cpu; ports; exited; exit_code; video; host_files; dirs; cwd;
        handles = _; fcbs; dta; psp_seg; kbd_wait;
        ext_scan_pending; input_continuations; console_pending; kbd_requests; free_base;
        free_top; blocks; find_queue; stubs;
        exec_frames = _ (* with [handles], through [handle_pool] *);
        open_files = _ (* derived from [handles]/[exec_frames]; rebuilt on
                           read, nothing of its own to write *);
        last_child_code; epoch_year; epoch_month; epoch_day; epoch_hour;
        epoch_min; epoch_sec; dos_days; ems_pages; ems_mapped; ems_saved; ems_names;
        mouse; xms;
        on_unserved = _ (* a host observer, not machine state *) ; on_int = _ (* a host observer, not machine state *) } = t
  in
  let put what r v = C.put w ~what r v in
  put "cpu model" C.byte (model_code (Cpu86.model cpu));
  let { Cpu86.saved_regs; saved_segs; saved_ip; saved_flags; saved_halted;
        saved_cycles; saved_386 } = Cpu86.save_state cpu
  in
  C.put_int_array w ~what:"registers" reg saved_regs;
  C.put_int_array w ~what:"segments" reg saved_segs;
  put "ip" instruction_pointer saved_ip;
  put "flags" reg saved_flags;
  C.put_bool w saved_halted;
  put "cycles" C.count saved_cycles;
  (match saved_386 with
   | Some { Cpu86.saved_regs_hi; saved_fs; saved_gs; saved_cr0; saved_cr2; saved_cr3;
            saved_gdtr_base; saved_gdtr_limit; saved_idtr_base; saved_idtr_limit;
            saved_dr; saved_tr; saved_bases; saved_limits; saved_code32; saved_stack32;
            saved_ldt_selector; saved_ldt_base; saved_ldt_limit;
            saved_task_selector; saved_task_base; saved_task_limit } ->
     C.put_int_array w ~what:"upper halves" reg saved_regs_hi;
     put "fs" reg saved_fs;
     put "gs" reg saved_gs;
     put "cr0" dword saved_cr0;
     put "cr2" dword saved_cr2;
     put "cr3" dword saved_cr3;
     put "gdtr base" dword saved_gdtr_base;
     put "gdtr limit" reg saved_gdtr_limit;
     put "idtr base" dword saved_idtr_base;
     put "idtr limit" reg saved_idtr_limit;
     C.put_int_array w ~what:"debug registers" dword saved_dr;
     C.put_int_array w ~what:"test registers" dword saved_tr;
     C.put_int_array w ~what:"segment bases" dword saved_bases;
     C.put_int_array w ~what:"segment limits" segment_limit saved_limits;
     C.put_bool w saved_code32;
     C.put_bool w saved_stack32;
     put "ldtr selector" reg saved_ldt_selector;
     put "ldtr base" dword saved_ldt_base;
     put "ldtr limit" segment_limit saved_ldt_limit;
     put "tr selector" reg saved_task_selector;
     put "tr base" dword saved_task_base;
     put "tr limit" segment_limit saved_task_limit
   | None -> ());
  C.put_bytes w mem;
  Dos_video.write_state w video;
  Dos_ports.write_state w ports;
  C.put_bool w exited;
  put "exit code" C.byte exit_code;
  put_list w ~what:"host file" (fun (k, v) -> C.put_string w k; C.put_bytes w v)
    (sorted_bindings host_files);
  put_list w ~what:"directory" (fun (k, ()) -> C.put_string w k) (sorted_bindings dirs);
  C.put_string w (Dos_path.key cwd);
  let pool, buffers, live, frames = handle_pool t in
  put_list w ~what:"handle buffer" (put_buffer w) buffers;
  put_list w ~what:"handle record" (put_handle w) pool;
  put_pairs w ~what:"handle" ~a:handle_number ~b:C.count live;
  put_list w ~what:"FCB"
    (fun (k, (b, n)) -> put "FCB address" C.physical k; C.put_bytes w b;
      put "FCB position" file_pos n)
    (sorted_bindings fcbs);
  put "dta" C.physical dta;
  put "psp" C.word psp_seg;
  C.put_bool w kbd_wait;
  put "pending extended scan" C.byte ext_scan_pending;
  put_list w ~what:"input continuation" (put_input_continuation w) input_continuations;
  C.put_string w console_pending;
  put "keyboard requests" C.count kbd_requests;
  put "free base" C.word free_base;
  put "free top" C.word free_top;
  put_pairs w ~what:"block" ~a:C.word ~b:C.word blocks;
  put_list w ~what:"find queue"
    (function
      | File_hit k -> C.put_bool w true; C.put_string w k
      | Dir_hit name -> C.put_bool w false; C.put_string w name)
    find_queue;
  put_pairs w ~what:"stub" ~a:vector ~b:C.word stubs;
  put "EXEC frame count" C.count (List.length frames);
  List.iter2 (put_frame w) t.exec_frames frames;
  put "last child code" C.byte last_child_code;
  (* [Dos_machine.set_clock] takes any ints; a snapshot carries any. *)
  List.iter (put "clock" C.any)
    [ epoch_year; epoch_month; epoch_day; epoch_hour; epoch_min; epoch_sec ];
  put "DOS days" C.count dos_days;
  Dos_xms.write_state w xms;
  put_list w ~what:"EMS handle"
    (fun (k, pages) ->
      put "EMS handle" ems_handle_key k;
      put_list w ~what:"EMS page" (C.put_bytes w) (Array.to_list pages))
    (sorted_bindings ems_pages);
  put_list w ~what:"EMS saved map"
    (fun (k, m) ->
      put "EMS saved map" ems_handle_key k;
      put_list w ~what:"EMS saved mapping" (put_shown w) (Array.to_list m))
    (sorted_bindings ems_saved);
  put_list w ~what:"EMS name"
    (fun (k, name) ->
      put "EMS name" ems_handle_key k;
      C.put_string w name)
    (sorted_bindings ems_names);
  put_list w ~what:"EMS mapping" (put_shown w) (Array.to_list ems_mapped);
  let { mouse_present; mouse_x; mouse_y; mouse_buttons; mouse_cursor_flag;
        mouse_graphics_cursor; mouse_text_cursor;
        mouse_dx; mouse_dy; mouse_motion; mouse_carry_x; mouse_carry_y;
        mouse_handler_mask; mouse_handler_seg;
        mouse_handler_off; mouse_presses; mouse_releases; mouse_range_x;
        mouse_range_y; mouse_drawn } = mouse
  in
  C.put_bool w mouse_present;
  put "mouse x" C.any mouse_x;
  put "mouse y" C.any mouse_y;
  put "mouse buttons" C.any mouse_buttons;
  put "mouse cursor flag" cursor_flag mouse_cursor_flag;
  (match mouse_graphics_cursor with
   | Default_arrow -> put "graphics cursor" cursor_kind 0
   | Custom_cursor { hot_x; hot_y; screen_mask; cursor_mask } ->
     put "graphics cursor" cursor_kind 1;
     put "cursor hot x" C.word hot_x;
     put "cursor hot y" C.word hot_y;
     C.put_int_array w ~what:"cursor screen mask" C.word screen_mask;
     C.put_int_array w ~what:"cursor mask" C.word cursor_mask);
  (match mouse_text_cursor with
   | Software_text { screen_mask; cursor_mask } ->
     put "text cursor" cursor_kind 0;
     put "text screen mask" C.word screen_mask;
     put "text cursor mask" C.word cursor_mask
   | Hardware_text { first_line; last_line } ->
     put "text cursor" cursor_kind 1;
     put "text cursor first line" C.word first_line;
     put "text cursor last line" C.word last_line);
  put "mouse dx" C.any mouse_dx;
  put "mouse dy" C.any mouse_dy;
  let { mickeys_x; mickeys_y; speed_x; speed_y; double_speed } = mouse_motion in
  put "mouse mickeys x" mouse_ratio mickeys_x;
  put "mouse mickeys y" mouse_ratio mickeys_y;
  put "mouse speed x" mouse_speed speed_x;
  put "mouse speed y" mouse_speed speed_y;
  put "mouse double speed" mouse_ratio double_speed;
  put "mouse carry x" mouse_carry mouse_carry_x;
  put "mouse carry y" mouse_carry mouse_carry_y;
  put "mouse handler mask" C.word mouse_handler_mask;
  put "mouse handler seg" C.word mouse_handler_seg;
  put "mouse handler off" C.word mouse_handler_off;
  List.iter
    (Array.iter (fun { times; last_x; last_y } ->
         put "mouse button count" C.count times;
         put "mouse button x" C.word last_x;
         put "mouse button y" C.word last_y))
    [ mouse_presses; mouse_releases ];
  List.iter
    (fun (lo, hi) ->
      put "mouse range low" C.word lo;
      put "mouse range high" C.word hi)
    [ mouse_range_x; mouse_range_y ];
  (match mouse_drawn with
  | Not_drawn -> put "drawn cursor" drawn_kind 0
  | Drawn_text { page; col; row; under } ->
    put "drawn cursor" drawn_kind 1;
    put "drawn cursor page" C.byte page;
    put "drawn cursor column" C.word col;
    put "drawn cursor row" C.word row;
    put "drawn cursor cell" C.word under
  | Drawn_graphics { left; top; width; height; under } ->
    put "drawn cursor" drawn_kind 2;
    put "drawn cursor left" C.word left;
    put "drawn cursor top" C.word top;
    put "drawn cursor width" drawn_side width;
    put "drawn cursor height" drawn_side height;
    C.put_int_array w ~what:"drawn cursor pixels" C.byte under);
  write_device_records w t

let save t =
  match check_consistency t with
  | Error message -> Error (Unsaveable message)
  | Ok () ->
    let w = C.writer () in
    match write_payload w t with
    | exception C.Unsaveable message -> Error (Unsaveable message)
    | () ->
      let payload = C.contents w in
      let version = Bytes.create version_len in
      Bytes.set_int64_be version 0 (Int64.of_int format_version);
      Ok
        (String.concat ""
           [ magic; Bytes.to_string version; Dos_core_identity.source_digest;
             Digest.string payload; payload ])

(* ---------- reading ---------- *)

(* Every element takes at least one byte, so a count above what is left is
   a lie the reader refuses before allocating for it. *)
let get_list r ~what get =
  List.init (C.get r ~what:(what ^ " count") (C.range 0 (C.remaining r))) (fun _ -> get ())

let get_pairs r ~what ~a ~b =
  get_list r ~what (fun () -> let x = C.get r ~what a in let y = C.get r ~what b in (x, y))

(* A path key, refused unless it is one Dos_path.key gives. *)
let get_path r =
  match Dos_path.of_key (C.get_string r) with
  | Some p -> p
  | None -> C.fail "a path key that is not a DOS path"

let get_key r = Dos_path.key (get_path r)

let get_shown r =
  if C.get_bool r then begin
    let h = C.get r ~what:"EMS mapping" ems_handle_key in
    let p = C.get r ~what:"EMS mapping" C.word in
    Some (h, p)
  end
  else None

let get_frame r ~what =
  let m = Array.of_list (get_list r ~what (fun () -> get_shown r)) in
  if Array.length m <> Dos_ems.frame_pages then C.fail "EMS frame size differs";
  m

let fill_table tbl bindings =
  Hashtbl.reset tbl;
  List.iter
    (fun (k, v) ->
      if Hashtbl.mem tbl k then C.fail "a key appears twice";
      Hashtbl.replace tbl k v)
    bindings

let get_int_array r ~what ~len rng =
  let a = Array.make len 0 in
  C.fill_int_array r ~what rng a;
  a

let get_service_return r =
  if not (C.get_bool r) then Direct_return
  else
    let get () = C.get r ~what:"service return frame" C.word in
    let frame_ss = get () in
    let frame_sp = get () in
    let status_mask = get () in
    Interrupt_return { frame_ss; frame_sp; status_mask }

let get_line_input r =
  let text = C.get_string r in
  let echo_widths = get_list r ~what:"input echo widths"
      (fun () -> C.get r ~what:"input echo width" (C.range 1 8)) in
  { text; echo_widths }

let get_input_request r =
  match C.get r ~what:"input request" input_request_tags with
  | 0 -> Bios_key
  | 4 -> Bios_wait
  | 1 -> Dos_input (Read_character { echo = C.get_bool r })
  | 2 ->
    let base = C.get r ~what:"input buffer address" C.physical in
    let capacity = C.get r ~what:"input buffer capacity" (C.range 1 255) in
    let line = get_line_input r in
    Dos_input (Read_buffered_line { base; capacity; line })
  | 3 ->
    let destination = C.get r ~what:"input buffer address" C.physical in
    let length = C.get r ~what:"console read length" (C.range 1 65535) in
    let line = get_line_input r in
    Dos_input (Read_console_line { destination; length; line })
  | _ -> C.fail "invalid input request"

let read_payload r =
  (* A fresh machine brings the closures (memory, ports, the interrupt hook)
     and the containers; everything else is overwritten from the bytes. *)
  let model =
    match model_of_code (C.get r ~what:"cpu model" C.byte) with
    | Some model -> model
    | None -> C.fail "invalid cpu model"
  in
  let t = Dos_machine.create ~model () in
  let get what rng = C.get r ~what rng in
  let saved_regs = get_int_array r ~what:"registers" ~len:8 reg in
  let saved_segs = get_int_array r ~what:"segments" ~len:4 reg in
  let saved_ip = get "ip" instruction_pointer in
  let saved_flags = get "flags" reg in
  let saved_halted = C.get_bool r in
  let saved_cycles = get "cycles" C.count in
  let saved_386 =
    match model with
    | Cpu86.I80386 ->
      let saved_regs_hi = get_int_array r ~what:"upper halves" ~len:8 reg in
      let saved_fs = get "fs" reg in
      let saved_gs = get "gs" reg in
      let saved_cr0 = get "cr0" dword in
      if saved_cr0 land Cpu86.cr0_pg <> 0 && saved_cr0 land Cpu86.cr0_pe = 0 then
        C.fail "CR0.PG is on with CR0.PE off";
      let saved_cr2 = get "cr2" dword in
      let saved_cr3 = get "cr3" dword in
      let saved_gdtr_base = get "gdtr base" dword in
      let saved_gdtr_limit = get "gdtr limit" reg in
      let saved_idtr_base = get "idtr base" dword in
      let saved_idtr_limit = get "idtr limit" reg in
      let saved_dr = get_int_array r ~what:"debug registers" ~len:8 dword in
      let saved_tr = get_int_array r ~what:"test registers" ~len:2 dword in
      let saved_bases = get_int_array r ~what:"segment bases" ~len:6 dword in
      let saved_limits = get_int_array r ~what:"segment limits" ~len:6 segment_limit in
      let saved_code32 = C.get_bool r in
      let saved_stack32 = C.get_bool r in
      let saved_ldt_selector = get "ldtr selector" reg in
      let saved_ldt_base = get "ldtr base" dword in
      let saved_ldt_limit = get "ldtr limit" segment_limit in
      let saved_task_selector = get "tr selector" reg in
      let saved_task_base = get "tr base" dword in
      let saved_task_limit = get "tr limit" segment_limit in
      Some { Cpu86.saved_regs_hi; saved_fs; saved_gs; saved_cr0; saved_cr2; saved_cr3;
             saved_gdtr_base; saved_gdtr_limit; saved_idtr_base; saved_idtr_limit;
             saved_dr; saved_tr; saved_bases; saved_limits; saved_code32; saved_stack32;
             saved_ldt_selector; saved_ldt_base; saved_ldt_limit;
             saved_task_selector; saved_task_base; saved_task_limit }
    | Cpu86.I8086 | Cpu86.I80186 | Cpu86.I80286 -> None
  in
  Cpu86.load_state t.cpu
    { Cpu86.saved_regs; saved_segs; saved_ip; saved_flags; saved_halted; saved_cycles;
      saved_386 };
  C.fill_bytes r t.mem;
  Dos_video.read_state r t.video;
  Dos_ports.read_state r t.ports;
  t.exited <- C.get_bool r;
  t.exit_code <- get "exit code" C.byte;
  fill_table t.host_files
    (get_list r ~what:"host file" (fun () -> let k = get_key r in (k, C.get_bytes r)));
  fill_table t.dirs (get_list r ~what:"directory" (fun () -> (get_key r, ())));
  t.cwd <- get_path r;
  let buffers =
    Array.of_list (get_list r ~what:"handle buffer" (fun () -> ref (C.get_bytes r)))
  in
  let pool =
    Array.of_list
      (get_list r ~what:"handle record" (fun () ->
           let target =
             match get "handle target" target_tag with
             | 0 ->
               let hname = C.get_string r in
               let buffer_idx = get "handle buffer" C.count in
               if buffer_idx >= Array.length buffers then C.fail "a handle names no buffer"
               else File { hname; data = buffers.(buffer_idx) }
             | 1 -> Device Con
             | 2 -> Device Aux
             | 3 -> Device Prn
             | 4 -> Device Emm
             | _ -> C.fail "invalid handle target"
           in
           let access =
             match get "handle access" access_tag with
             | 0 -> Read_only
             | 1 -> Write_only
             | 2 -> Read_write
             | _ -> C.fail "invalid handle access"
           in
           let inheritable = C.get_bool r in
           { target; access; inheritable; pos = get "handle position" file_pos }))
  in
  let resolve = List.map (fun (n, i) ->
      if i >= Array.length pool then C.fail "a handle names no record" else (n, pool.(i)))
  in
  (* [open_files] is a lookup accelerator, not authority -- every name it
     needs to know is already in [pool], each with the one buffer every
     record sharing that name points at (by construction: [handle_pool]
     never puts two different buffers under the same live name). Rebuild
     it here so the next [Dos_dos.open_file] on a name already open
     joins the restored buffer instead of starting a fresh, disconnected
     one. *)
  Hashtbl.reset t.open_files;
  Array.iter
    (fun h ->
       match h.target with
       | File { hname; data } -> if hname <> "" then Hashtbl.replace t.open_files hname data
       | Device _ -> ())
    pool;
  fill_table t.handles (resolve (get_pairs r ~what:"handle" ~a:handle_number ~b:C.count));
  fill_table t.fcbs
    (get_list r ~what:"FCB" (fun () ->
         let k = get "FCB address" C.physical in
         let b = C.get_bytes r in
         (k, (b, get "FCB position" file_pos))));
  t.dta <- get "dta" C.physical;
  t.psp_seg <- get "psp" C.word;
  t.kbd_wait <- C.get_bool r;
  t.ext_scan_pending <- get "pending extended scan" C.byte;
  set_input_continuations t @@ get_list r ~what:"input continuation" (fun () ->
        let request = get_input_request r in
        let return_cs = get "input return boundary" C.word in
        let return_ip = get "input return boundary" C.word in
        let return_ss = get "input return boundary" C.word in
        let return_sp = get "input return boundary" C.word in
        let return_control_flags = get "input return control flags" C.word in
        let service_return = get_service_return r in
        { request; return_cs; return_ip; return_ss; return_sp;
          return_control_flags; service_return });
  t.console_pending <- C.get_string r;
  t.kbd_requests <- get "keyboard requests" C.count;
  t.free_base <- get "free base" C.word;
  t.free_top <- get "free top" C.word;
  t.blocks <- get_pairs r ~what:"block" ~a:C.word ~b:C.word;
  t.find_queue <-
    get_list r ~what:"find queue" (fun () ->
        if C.get_bool r then File_hit (get_key r) else Dir_hit (C.get_string r));
  t.stubs <- get_pairs r ~what:"stub" ~a:vector ~b:C.word;
  let frame_count = get "EXEC frame count" (C.range 0 (C.remaining r)) in
  t.exec_frames <-
    List.init frame_count (fun _ ->
        let snap_regs = get_int_array r ~what:"frame registers" ~len:8 reg in
        let snap_segs = get_int_array r ~what:"frame segments" ~len:4 reg in
        let snap_ip = get "frame ip" reg in
        let snap_flags = get "frame flags" reg in
        let parent_service_return = get_service_return r in
        let parent_psp = get "parent psp" C.word in
        let parent_dta = get "parent dta" C.physical in
        let parent_free_base = get "parent free base" C.word in
        let parent_free_top = get "parent free top" C.word in
        let parent_blocks = get_pairs r ~what:"parent block" ~a:C.word ~b:C.word in
        let parent_handles =
          resolve (get_pairs r ~what:"parent handle" ~a:handle_number ~b:C.count)
        in
        { parent = { snap_regs; snap_segs; snap_ip; snap_flags };
          parent_service_return;
          parent_psp; parent_dta; parent_free_base; parent_free_top;
          parent_blocks; parent_handles });
  t.last_child_code <- get "last child code" C.byte;
  t.epoch_year <- get "clock" C.any;
  t.epoch_month <- get "clock" C.any;
  t.epoch_day <- get "clock" C.any;
  t.epoch_hour <- get "clock" C.any;
  t.epoch_min <- get "clock" C.any;
  t.epoch_sec <- get "clock" C.any;
  t.dos_days <- get "DOS days" C.count;
  Dos_xms.read_state r t.xms;
  fill_table t.ems_pages
    (get_list r ~what:"EMS handle" (fun () ->
         let k = get "EMS handle" ems_handle_key in
         (k, Array.of_list (get_list r ~what:"EMS page" (fun () -> C.get_bytes r)))));
  fill_table t.ems_saved
    (get_list r ~what:"EMS saved map" (fun () ->
         let k = get "EMS saved map" ems_handle_key in
         (k, get_frame r ~what:"EMS saved mapping")));
  fill_table t.ems_names
    (get_list r ~what:"EMS name" (fun () ->
         let k = get "EMS name" ems_handle_key in
         (k, C.get_string r)));
  let mapped = get_frame r ~what:"EMS mapping" in
  Array.blit mapped 0 t.ems_mapped 0 (Array.length mapped);
  let m = t.mouse in
  m.mouse_present <- C.get_bool r;
  m.mouse_x <- get "mouse x" C.any;
  m.mouse_y <- get "mouse y" C.any;
  m.mouse_buttons <- get "mouse buttons" C.any;
  m.mouse_cursor_flag <- get "mouse cursor flag" cursor_flag;
  m.mouse_graphics_cursor <-
    (match get "graphics cursor" cursor_kind with
     | 0 -> Default_arrow
     | _ ->
       let hot_x = get "cursor hot x" C.word in
       let hot_y = get "cursor hot y" C.word in
       let mask what = get_int_array r ~what ~len:cursor_rows C.word in
       let screen_mask = mask "cursor screen mask" in
       let cursor_mask = mask "cursor mask" in
       Custom_cursor { hot_x; hot_y; screen_mask; cursor_mask });
  m.mouse_text_cursor <-
    (match get "text cursor" cursor_kind with
     | 0 ->
       let screen_mask = get "text screen mask" C.word in
       let cursor_mask = get "text cursor mask" C.word in
       Software_text { screen_mask; cursor_mask }
     | _ ->
       let first_line = get "text cursor first line" C.word in
       let last_line = get "text cursor last line" C.word in
       Hardware_text { first_line; last_line });
  m.mouse_dx <- get "mouse dx" C.any;
  m.mouse_dy <- get "mouse dy" C.any;
  let mickeys_x = get "mouse mickeys x" mouse_ratio in
  let mickeys_y = get "mouse mickeys y" mouse_ratio in
  let speed_x = get "mouse speed x" mouse_speed in
  let speed_y = get "mouse speed y" mouse_speed in
  let double_speed = get "mouse double speed" mouse_ratio in
  m.mouse_motion <- { mickeys_x; mickeys_y; speed_x; speed_y; double_speed };
  m.mouse_carry_x <- get "mouse carry x" mouse_carry;
  m.mouse_carry_y <- get "mouse carry y" mouse_carry;
  m.mouse_handler_mask <- get "mouse handler mask" C.word;
  m.mouse_handler_seg <- get "mouse handler seg" C.word;
  m.mouse_handler_off <- get "mouse handler off" C.word;
  List.iter
    (Array.iter (fun (l : button_log) ->
         l.times <- get "mouse button count" C.count;
         l.last_x <- get "mouse button x" C.word;
         l.last_y <- get "mouse button y" C.word))
    [ m.mouse_presses; m.mouse_releases ];
  let get_range () =
    let lo = get "mouse range low" C.word in
    let hi = get "mouse range high" C.word in
    if lo > hi then C.fail "mouse range low above high";
    (lo, hi)
  in
  m.mouse_range_x <- get_range ();
  m.mouse_range_y <- get_range ();
  m.mouse_drawn <-
    (match get "drawn cursor" drawn_kind with
     | 0 -> Not_drawn
     | 1 ->
       let page = get "drawn cursor page" C.byte in
       let col = get "drawn cursor column" C.word in
       let row = get "drawn cursor row" C.word in
       let under = get "drawn cursor cell" C.word in
       Drawn_text { page; col; row; under }
     | _ ->
       let left = get "drawn cursor left" C.word in
       let top = get "drawn cursor top" C.word in
       let width = get "drawn cursor width" drawn_side in
       let height = get "drawn cursor height" drawn_side in
       let under = get_int_array r ~what:"drawn cursor pixels" ~len:(width * height) C.byte in
       Drawn_graphics { left; top; width; height; under });
  read_device_records r t;
  C.end_of_input r;
  (match check_consistency t with
   | Ok () -> ()
   | Error message -> C.fail message);
  t

let header s =
  let ml = String.length magic in
  if String.length s < header_len || not (String.equal (String.sub s 0 ml) magic) then
    Error Not_a_snapshot
  else
    let format = Int64.to_int (String.get_int64_be s ml) in
    let core = String.sub s (ml + version_len) digest_hex_len in
    Ok { format; core }

let restore s =
  match header s with
  | Error e -> Error e
  | Ok { format; core = _ (* shown, never compared: the format decides *) } ->
    if format <> format_version then
      Error (Wrong_format { saved = format; supported = format_version })
    else
      let sum_at = header_len - checksum_len in
      let sum = String.sub s sum_at checksum_len in
      let payload = String.sub s header_len (String.length s - header_len) in
      if not (String.equal sum (Digest.string payload)) then
        Error (Corrupt "checksum mismatch")
      else (
        (* Only the decoder's own refusal is [Corrupt]. Any other exception
           is a bug in this module or the machine and propagates. *)
        match read_payload (C.reader payload) with
        | t -> Ok t
        | exception C.Invalid message -> Error (Corrupt message))
