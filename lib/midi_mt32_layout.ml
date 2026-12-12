(* Where the MT-32's memory keeps each area, and its power-on state. Shared
   by Midi_mt32_memory, which writes and reads it, and
   Midi_mt32_memory_state, which saves it; nothing else sees it. *)

module P = Midi_mt32_profile

(* Three 7-bit address bytes to a byte offset (Munt MT32EMU_MEMADDR). *)
let linear a = ((a land 0x7F0000) lsr 2) lor ((a land 0x7F00) lsr 1) lor (a land 0x7F)

let parts = P.parts
let rhythm_part = parts
let part_count = P.part_count
let patch_temp_size = P.patch_max_size
let patch_size = 8
let patches = 128
let key_size = P.key_size
let system_size = P.system_max_size
let user_timbres = 64
let bank_m = 128
let bank_m_end = bank_m + user_timbres

type kind = Patch_temp | Rhythm_temp | Timbre_temp | Patches | Timbres | System
type region = { kind : kind; start : int; entry : int; entries : int }

let patch_temp_at = linear 0x030000
let rhythm_temp_at = linear 0x030110
let timbre_temp_at = linear 0x040000

(* MemoryRegion.h:95-117. The display (20 00 00) is not kept: a write
   there is dropped like one to no area. *)
let regions =
  [
    { kind = Patch_temp; start = patch_temp_at; entry = patch_temp_size; entries = part_count };
    { kind = Rhythm_temp; start = rhythm_temp_at; entry = key_size; entries = P.rhythm_keys };
    { kind = Timbre_temp; start = timbre_temp_at; entry = P.timbre_size; entries = parts };
    { kind = Patches; start = linear 0x050000; entry = patch_size; entries = patches };
    { kind = Timbres; start = linear 0x080000; entry = P.padded_timbre; entries = user_timbres };
    { kind = System; start = linear 0x100000; entry = system_size; entries = 1 };
  ]

let region_end r = r.start + (r.entry * r.entries)
let find a = List.find_opt (fun r -> a >= r.start && a < region_end r) regions

(* System area (Structures.h:120-128) *)
let master_tune_cell = 0
let channel_cell = 13

(* Power-on values (Synth.cpp:893-933) *)
let power_patch = [| 0; 0; 24; 50; 12; 0; 1; 0 |]
(* timbre group, timbre number, key shift, fine tune, bender range,
   assign mode, reverb switch, unused *)
let power_system_head = [| 0x4A; 0; 5; 3 |] (* master tune, reverb mode, time, level *)
let power_volume = 100
let power_level = 80
let level_cell = 8
let pan_cell = 9

(* The rest of a patch (Structures.h:111-118), a rhythm key
   (Structures.h:143-147) and the system area (Structures.h:160-168) *)
let group_cell = 0
let number_cell = 1
let key_shift_cell = 2
let fine_tune_cell = 3
let bender_range_cell = 4
let assign_mode_cell = 5
let drum_timbre_cell = 0
let drum_level_cell = 1
let drum_pan_cell = 2
let reserve_cell = 4
let master_volume_cell = 22
let first_drum_key = 24
let bender_range_max = 24
let level_max = 100
let pan_max = 14
let power_tail_cell = 11 (* the second unused byte after pan starts at 127 *)
let power_tail = 127

(* A timbre temp cell that holds [from_source] has the byte of its
   part's ROM timbre ([sources]); any other value is the byte itself. *)
let from_source = -1
let no_source = -1

type areas = {
  patch_temp : Bytes.t;
  rhythm_temp : Bytes.t;
  timbre_temp : int array;
  sources : int array;  (* per melodic part: the ROM timbre of its timbre temp, or [no_source] *)
  patches : Bytes.t;
  timbres : Bytes.t;  (* bank M: [user_timbres] padded timbres *)
  system : Bytes.t;
}

type t = { now : areas; power : areas; profile : P.t; mutable tuned : bool }

let copy_areas a =
  {
    patch_temp = Bytes.copy a.patch_temp;
    rhythm_temp = Bytes.copy a.rhythm_temp;
    timbre_temp = Array.copy a.timbre_temp;
    sources = Array.copy a.sources;
    patches = Bytes.copy a.patches;
    timbres = Bytes.copy a.timbres;
    system = Bytes.copy a.system;
  }

let blit_areas ~src ~dst =
  let b s d = Bytes.blit s 0 d 0 (Bytes.length s) in
  let i s d = Array.blit s 0 d 0 (Array.length s) in
  b src.patch_temp dst.patch_temp;
  b src.rhythm_temp dst.rhythm_temp;
  i src.timbre_temp dst.timbre_temp;
  i src.sources dst.sources;
  b src.patches dst.patches;
  b src.timbres dst.timbres;
  b src.system dst.system

(* The profile limits a patch's timbre group to 3 and number to 63, and
   every write is lowered to them, so [timbre] is 0-255. Bank M is kept
   here; any other bank is the ROM's, which never changes, so the timbre
   temp names it and takes its bytes when they are read. *)
let reload a part =
  let p = part * patch_temp_size in
  let timbre =
    (Bytes.get_uint8 a.patch_temp (p + group_cell) * user_timbres) + Bytes.get_uint8 a.patch_temp (p + number_cell)
  in
  let first = part * P.timbre_size in
  if timbre >= bank_m && timbre < bank_m_end then begin
    let from = (timbre - bank_m) * P.padded_timbre in
    for k = 0 to P.timbre_size - 1 do
      a.timbre_temp.(first + k) <- Bytes.get_uint8 a.timbres (from + k)
    done;
    a.sources.(part) <- no_source
  end
  else begin
    Array.fill a.timbre_temp first P.timbre_size from_source;
    a.sources.(part) <- timbre
  end

(* Part.cpp:206-241: [false] for the rhythm part, which has no program *)
let program_areas a ~part program =
  if part = rhythm_part then false
  else begin
    Bytes.blit a.patches (program * patch_size) a.patch_temp (part * patch_temp_size) patch_size;
    reload a part;
    true
  end

let power_on (profile : P.t) =
  let patch_temp = Bytes.make (part_count * patch_temp_size) '\000' in
  for i = 0 to part_count - 1 do
    let p = i * patch_temp_size in
    Array.iteri (fun c v -> Bytes.set_uint8 patch_temp (p + c) v) power_patch;
    Bytes.set_uint8 patch_temp (p + level_cell) power_level;
    Bytes.set patch_temp (p + pan_cell) profile.pan.[i];
    Bytes.set_uint8 patch_temp (p + power_tail_cell) power_tail
  done;
  let patches =
    Bytes.init (patches * patch_size) (fun i ->
        let n = i / patch_size in
        Char.chr
          (match i mod patch_size with
           | 0 -> n / user_timbres
           | 1 -> n mod user_timbres
           | c -> power_patch.(c)))
  in
  let system =
    String.concat ""
      [
        String.init (Array.length power_system_head) (fun i -> Char.chr power_system_head.(i));
        profile.reserve;
        String.init part_count (fun i -> Char.chr (i + 1));
        String.make 1 (Char.chr power_volume);
      ]
  in
  let a =
    {
      patch_temp;
      rhythm_temp = Bytes.of_string profile.rhythm_setup;
      timbre_temp = Array.make (parts * P.timbre_size) from_source;
      sources = Array.make parts no_source;
      patches;
      timbres = Bytes.make (user_timbres * P.padded_timbre) '\000';
      system = Bytes.of_string system;
    }
  in
  String.iteri (fun part c -> ignore (program_areas a ~part (Char.code c))) profile.programs;
  a

(* The largest value of byte [o] of an area (MemoryRegion.h): the
   maxima repeat every entry of the area *)
let cell_max t r o =
  let c = o mod r.entry in
  let p = t.profile in
  match r.kind with
  | Patch_temp | Patches -> Char.code p.patch_max.[c]
  | Rhythm_temp -> Char.code p.rhythm_max.[c]
  | Timbre_temp | Timbres -> P.timbre_cell_max p c
  | System -> Char.code p.system_max.[c]
