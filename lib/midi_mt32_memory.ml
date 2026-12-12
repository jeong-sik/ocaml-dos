(* The MT-32's memory. See midi_mt32_memory.mli. *)

(* the areas, their power-on state and P = Midi_mt32_profile *)
include Midi_mt32_layout

type change = Timbre_reloaded of int | Assignment_touched of int

type outcome =
  | Ignored
  | Bad_checksum
  | Other_command of int
  | Reset
  | Written of { changes : change list; dropped : int }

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

let tune_centre = 64
let tune_step = 171 (* 64 steps of the cell: 171/4096 octave, about half a semitone *)
let tune_shift = 6

let program t ~part p = if program_areas t.now ~part p then [ Timbre_reloaded part ] else []

let create profile =
  let now = power_on profile in
  { now; power = copy_areas now; profile; tuned = false }

(* The power-on areas are only read, so a copy shares them. *)
let copy t = { t with now = copy_areas t.now }

let profile t = t.profile
let save = Midi_mt32_memory_state.save
let load = Midi_mt32_memory_state.load

let reset t =
  blit_areas ~src:t.power ~dst:t.now;
  t.tuned <- false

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
        if i = rhythm_part || (i = first && off mod patch_temp_size > 2) then None
        else begin
          reload t.now i;
          Some (Timbre_reloaded i)
        end)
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
