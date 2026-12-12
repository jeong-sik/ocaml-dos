(* The MT-32's memory. See midi_mt32_memory.mli. *)

module P = Midi_mt32_profile

type change = Timbre_reloaded of int | Assignment_touched of int

type outcome =
  | Ignored
  | Bad_checksum
  | Other_command of int
  | Reset
  | Written of { changes : change list; dropped : int }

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

(* A device-relative address (device 00h-0Fh) below each of these is a
   part's patch temp, rhythm setup or a part's timbre temp
   (Synth.cpp:1556-1620). *)
let channel_patch_end = linear 0x010000
let channel_rhythm_end = linear 0x020000
let channel_timbre_end = linear 0x030000

(* SysEx (Synth.cpp:1340-1402) *)
let roland = 0x41
let mt32_model = 0x16
let dt1 = 0x12
let global_device = 0x10
let header = 4 (* 41h, device, 16h, command *)
let address_bytes = 3
let all_reset = 0x7F
let seven_bits = 0x7F

(* System area (Structures.h:120-128) *)
let master_tune_cell = 0
let channel_cell = 13
let tune_centre = 64
let tune_step = 171 (* 64 steps of the cell: 171/4096 octave, about half a semitone *)
let tune_shift = 6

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
  end;
  Timbre_reloaded part

(* Part.cpp:206-241 *)
let program_areas a ~part program =
  if part = rhythm_part then []
  else begin
    Bytes.blit a.patches (program * patch_size) a.patch_temp (part * patch_temp_size) patch_size;
    [ reload a part ]
  end

let program t ~part p = program_areas t.now ~part p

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

let create profile =
  let now = power_on profile in
  { now; power = copy_areas now; profile; tuned = false }

(* The power-on areas are only read, so a copy shares them. *)
let copy t = { t with now = copy_areas t.now }

let profile t = t.profile

let reset t =
  blit_areas ~src:t.power ~dst:t.now;
  t.tuned <- false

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

let set_cell t r o v =
  let a = t.now in
  match r.kind with
  | Patch_temp -> Bytes.set_uint8 a.patch_temp o v
  | Rhythm_temp -> Bytes.set_uint8 a.rhythm_temp o v
  | Timbre_temp -> a.timbre_temp.(o) <- v
  | Patches -> Bytes.set_uint8 a.patches o v
  | Timbres -> Bytes.set_uint8 a.timbres o v
  | System -> Bytes.set_uint8 a.system o v

let range lo hi = List.init (max 0 (hi - lo + 1)) (fun i -> lo + i)

(* What a write to [off, off + len) of an area does besides storing
   (Synth.cpp:1741-1960). *)
let effects t r ~off ~len =
  match r.kind with
  | Patch_temp ->
    (* A part whose first touched byte comes after its key shift (cell
       3 on) keeps its timbre temp; every later part touched reloads it. *)
    let first = off / patch_temp_size and last = (off + len - 1) / patch_temp_size in
    List.filter_map
      (fun i ->
        if i = rhythm_part || (i = first && off mod patch_temp_size > 2) then None else Some (reload t.now i))
      (range first last)
  | System ->
    if off <= master_tune_cell && master_tune_cell < off + len then t.tuned <- true;
    (* Munt also resets the part after the last one touched
       (Synth.cpp:1937-1942); the device resets the parts whose
       assignment was touched (Synth.cpp:2044), which this does. *)
    List.filter_map
      (fun p ->
        let cell = channel_cell + p in
        if off <= cell && cell < off + len then Some (Assignment_touched p) else None)
      (range 0 rhythm_part)
  | Rhythm_temp | Timbre_temp | Patches | Timbres -> []

(* Store [len] bytes of [data] from [pos] at [a], which lies in [r] with
   [len] bytes of room, and return the changes. *)
let write_area t r ~a data ~pos ~len =
  let off = a - r.start in
  for i = 0 to len - 1 do
    let o = off + i in
    let m = cell_max t r o in
    if m <> 0 then set_cell t r o (min (Char.code data.[pos + i]) m)
  done;
  effects t r ~off ~len

(* Synth.cpp:1626-1646: area after area until the data ends or no area
   holds the address *)
let rec global t a data ~pos ~len (changes, dropped) =
  if len <= 0 then (changes, dropped)
  else
    match find a with
    | None -> (changes, dropped + len)
    | Some r ->
      let n = min len (region_end r - a) in
      let c = write_area t r ~a data ~pos ~len:n in
      global t (a + n) data ~pos:(pos + n) ~len:(len - n) (List.rev_append c changes, dropped)

let parts_of_channel t channel =
  List.filter (fun p -> Bytes.get_uint8 t.now.system (channel_cell + p) = channel) (range 0 rhythm_part)

(* [body] is the address and the data, without the checksum
   (Synth.cpp:1524-1624). *)
let write t ~device body =
  let n = String.length body in
  if n >= 1 && Char.code body.[0] = all_reset then begin
    reset t;
    Reset
  end
  else if n < address_bytes then Written { changes = []; dropped = 0 }
  else begin
    let address = (Char.code body.[0] lsl 16) lor (Char.code body.[1] lsl 8) lor Char.code body.[2] in
    let a = linear address and len = n - address_bytes in
    let at addr acc = global t addr body ~pos:address_bytes ~len acc in
    let each_part base ~size =
      match parts_of_channel t device with
      | [] -> at base ([], 0)
      | ps -> List.fold_left (fun acc p -> at (base + if p = rhythm_part then 0 else p * size) acc) ([], 0) ps
    in
    let changes, dropped =
      if device = global_device then at a ([], 0)
      else if a < channel_patch_end then each_part (a + patch_temp_at) ~size:patch_temp_size
      else if a < channel_rhythm_end then at (a - channel_patch_end + rhythm_temp_at) ([], 0)
      else if a < channel_timbre_end then each_part (a - channel_rhythm_end + timbre_temp_at) ~size:P.timbre_size
      else ([], len)
    in
    Written { changes = List.rev changes; dropped }
  end

let sysex t s =
  let n = String.length s in
  let b i = Char.code s.[i] in
  (* a header and at least one byte with the checksum *)
  if
    n < header + 2
    || b 0 <> roland
    || b 2 <> mt32_model
    || b 1 > global_device
    || String.exists (fun c -> Char.code c > seven_bits) s
  then Ignored
  else begin
    let sum = ref 0 in
    for i = header to n - 1 do
      sum := !sum + b i
    done;
    if !sum land seven_bits <> 0 then Bad_checksum
    else if b 3 <> dt1 then Other_command (b 3)
    else write t ~device:(b 1) (String.sub s header (n - header - 1))
  end

(* Byte [k] of ROM timbre [timbre] *)
let rom_byte ~rom_timbres timbre k = Char.code rom_timbres.[(timbre * P.padded_timbre) + k]

let timbre_temp_byte t ~rom_timbres o =
  let v = t.now.timbre_temp.(o) in
  if v = from_source then rom_byte ~rom_timbres t.now.sources.(o / P.timbre_size) (o mod P.timbre_size) else v

let peek t ~rom_timbres address =
  let a = linear address in
  match find a with
  | None -> None
  | Some r ->
    let o = a - r.start in
    let n = t.now in
    Some
      (match r.kind with
       | Patch_temp -> Bytes.get_uint8 n.patch_temp o
       | Rhythm_temp -> Bytes.get_uint8 n.rhythm_temp o
       | Timbre_temp -> timbre_temp_byte t ~rom_timbres o
       | Patches -> Bytes.get_uint8 n.patches o
       | Timbres -> Bytes.get_uint8 n.timbres o
       | System -> Bytes.get_uint8 n.system o)

let master_tune t =
  if t.tuned then ((Bytes.get_uint8 t.now.system master_tune_cell - tune_centre) * tune_step) asr tune_shift else 0

type patch = { key_shift : int; fine_tune : int; bender_range : int; assign_mode : int; level : int; pan : int }

let patch t ~part =
  let cell c = Bytes.get_uint8 t.now.patch_temp ((part * patch_temp_size) + c) in
  {
    key_shift = cell key_shift_cell;
    fine_tune = cell fine_tune_cell;
    bender_range = cell bender_range_cell;
    assign_mode = cell assign_mode_cell;
    level = cell level_cell;
    pan = cell pan_cell;
  }

type drum = { drum_timbre : int; drum_level : int; drum_pan : int }

let drum t ~key =
  let i = key - first_drum_key in
  if i < 0 || i >= P.rhythm_keys then None
  else
    let cell c = Bytes.get_uint8 t.now.rhythm_temp ((i * key_size) + c) in
    Some { drum_timbre = cell drum_timbre_cell; drum_level = cell drum_level_cell; drum_pan = cell drum_pan_cell }

let timbre_temp t ~part ~rom_timbres =
  String.init P.timbre_size (fun k -> Char.chr (timbre_temp_byte t ~rom_timbres ((part * P.timbre_size) + k)))

let timbre t n ~rom_timbres =
  if n >= bank_m && n < bank_m_end then Bytes.sub_string t.now.timbres ((n - bank_m) * P.padded_timbre) P.timbre_size
  else String.init P.timbre_size (fun k -> Char.chr (rom_byte ~rom_timbres n k))

let master_volume t = Bytes.get_uint8 t.now.system master_volume_cell
let reserve t ~part = Bytes.get_uint8 t.now.system (reserve_cell + part)

type setting = Bender_range | Level | Pan

let set t ~part setting v =
  let cell, top =
    match setting with
    | Bender_range -> (bender_range_cell, bender_range_max)
    | Level -> (level_cell, level_max)
    | Pan -> (pan_cell, pan_max)
  in
  if v < 0 || v > top then invalid_arg "Midi_mt32_memory.set";
  Bytes.set_uint8 t.now.patch_temp ((part * patch_temp_size) + cell) v
