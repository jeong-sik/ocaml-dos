(* A SoundFont 2 bank. See midi_sf2.mli. Section numbers are those of the
   SoundFont Technical Specification 2.04. *)

type modulator = { source : int; dest : int; amount : int; amount_source : int; transform : int }
type zone = { gens : (int * int) list; mods : modulator list; target : int }
type instrument = { global : zone option; zones : zone array }
type preset = { name : string; program : int; bank : int; p_global : zone option; p_zones : zone array }

type sample = {
  s_name : string;
  start : int;
  end_ : int;
  loop_start : int;
  loop_end : int;
  rate : int;
  root : int;
  correction : int;
}

type t = {
  smpl : string;
  presets : preset array;
  instruments : instrument array;
  samples : sample array;
}

let presets t = t.presets
let instruments t = t.instruments
let samples t = t.samples

let points t = String.length t.smpl / 2
let point t i = if i < 0 || i >= points t then 0 else String.get_int16_le t.smpl (2 * i)

let find_preset t ~bank ~program =
  Array.find_opt (fun (p : preset) -> p.bank = bank && p.program = program) t.presets

(* ---------- generator numbers (8.1.2) ---------- *)

let gen_start_offset = 0
let gen_end_offset = 1
let gen_loop_start_offset = 2
let gen_loop_end_offset = 3
let gen_start_coarse = 4
let gen_mod_lfo_to_pitch = 5
let gen_vib_lfo_to_pitch = 6
let gen_mod_env_to_pitch = 7
let gen_filter_fc = 8
let gen_filter_q = 9
let gen_mod_lfo_to_fc = 10
let gen_mod_env_to_fc = 11
let gen_end_coarse = 12
let gen_mod_lfo_to_volume = 13
let gen_pan = 17
let gen_mod_lfo_delay = 21
let gen_mod_lfo_freq = 22
let gen_vib_lfo_delay = 23
let gen_vib_lfo_freq = 24
let gen_mod_env_delay = 25
let gen_vol_env_delay = 33
let gen_instrument = 41
let gen_key_range = 43
let gen_vel_range = 44
let gen_loop_start_coarse = 45
let gen_keynum = 46
let gen_velocity = 47
let gen_attenuation = 48
let gen_loop_end_coarse = 50
let gen_coarse_tune = 51
let gen_fine_tune = 52
let gen_sample_id = 53
let gen_sample_modes = 54
let gen_scale_tuning = 56
let gen_exclusive_class = 57
let gen_root_key = 58
let gen_count = 61

let full_range = 0x7F00 (* lo 0, hi 127 *)
let timecents_floor = -12000 (* "<1 msec": 2^-10 s *)
let open_filter = 13500
let semitone_per_key = 100

(* 8.1.3's default column *)
let default g =
  if g = gen_filter_fc then open_filter
  else if g = gen_key_range || g = gen_vel_range then full_range
  else if g = gen_keynum || g = gen_velocity || g = gen_root_key then -1
  else if g = gen_scale_tuning then semitone_per_key
  else if
    g = gen_mod_lfo_delay || g = gen_vib_lfo_delay
    || (g >= gen_mod_env_delay && g <= gen_mod_env_delay + 5 && g <> gen_mod_env_delay + 4)
    || (g >= gen_vol_env_delay && g <= gen_vol_env_delay + 5 && g <> gen_vol_env_delay + 4)
  then timecents_floor
  else 0

let preset_level g =
  not
    (g = gen_start_offset || g = gen_end_offset || g = gen_loop_start_offset || g = gen_loop_end_offset
   || g = gen_start_coarse || g = gen_end_coarse || g = gen_loop_start_coarse || g = gen_keynum
   || g = gen_velocity || g = gen_loop_end_coarse || g = gen_sample_modes || g = gen_exclusive_class
   || g = gen_root_key || g = gen_sample_id)

(* ---------- reading ---------- *)

exception Bad of string

let bad fmt = Printf.ksprintf (fun s -> raise (Bad s)) fmt

let u16 s o = String.get_uint16_le s o
let s16 s o = String.get_int16_le s o
let u32 s o = Int32.to_int (String.get_int32_le s o) land 0xFFFF_FFFF

let name s o len =
  let raw = String.sub s o len in
  match String.index_opt raw '\000' with Some i -> String.sub raw 0 i | None -> raw

(* A RIFF chunk: its id and its body as an offset and a length into [s]. *)
type chunk = { id : string; off : int; len : int }

let chunks s ~off ~len =
  let stop = off + len in
  let rec go o acc =
    if o + 8 > stop then List.rev acc
    else
      let id = String.sub s o 4 and n = u32 s (o + 4) in
      if o + 8 + n > stop then bad "chunk %s runs past its parent" id;
      (* bodies are padded to an even length *)
      go (o + 8 + n + (n land 1)) ({ id; off = o + 8; len = n } :: acc)
  in
  go off []

let list_chunk s top kind =
  List.find_map
    (fun c ->
      if c.id = "LIST" && c.len >= 4 && String.sub s c.off 4 = kind then
        Some (chunks s ~off:(c.off + 4) ~len:(c.len - 4))
      else None)
    top

let sub_chunk subs id = List.find_opt (fun c -> c.id = id) subs

(* The records of a pdta table, terminal record included. *)
let records subs id size =
  match sub_chunk subs id with
  | None -> bad "no %s chunk" id
  | Some c ->
    if c.len mod size <> 0 then bad "%s is not a multiple of %d bytes" id size;
    let n = c.len / size in
    (n, fun i -> c.off + (i * size))

let read_mods s (n, at) =
  Array.init n (fun i ->
      let o = at i in
      { source = u16 s o; dest = u16 s (o + 2); amount = s16 s (o + 4); amount_source = u16 s (o + 6);
        transform = u16 s (o + 8) })

let read_gens s (n, at) = Array.init n (fun i -> (u16 s (at i), s16 s (at i + 2)))

(* The zones of [count] headers: header [i] owns bags [bag i] to
   [bag (i + 1)), bag [j] owns generators and modulators from its own
   indices to the next bag's. *)
let zones_of ~what ~link ~count ~bag_of_header ~bags ~gens ~mods =
  let nbags = Array.length bags in
  for i = 0 to count do
    let b = bag_of_header i in
    if b < 0 || b >= nbags || (i > 0 && b < bag_of_header (i - 1)) then bad "%s bag index %d" what b
  done;
  for j = 0 to nbags - 1 do
    let g, m = bags.(j) in
    if g > Array.length gens || m > Array.length mods then bad "%s bag %d past its tables" what j;
    if j > 0 then begin
      let g0, m0 = bags.(j - 1) in
      if g < g0 || m < m0 then bad "%s bags go backwards at %d" what j
    end
  done;
  let zone j =
    let g0, m0 = bags.(j) and g1, m1 = bags.(j + 1) in
    let gl = Array.to_list (Array.sub gens g0 (g1 - g0)) in
    let ml = Array.to_list (Array.sub mods m0 (m1 - m0)) in
    (* everything up to and including the link generator; what follows it
       is dropped *)
    let rec upto acc = function
      | [] -> (List.rev acc, None)
      | ((op, amount) as g) :: rest ->
        if op = link then (List.rev (g :: acc), Some (amount land 0xFFFF)) else upto (g :: acc) rest
    in
    let gens, target = upto [] gl in
    (gens, ml, target)
  in
  Array.init count (fun i ->
      let b0 = bag_of_header i and b1 = bag_of_header (i + 1) in
      let zs = List.init (b1 - b0) (fun k -> zone (b0 + k)) in
      let global, locals =
        match zs with
        | (gens, mods, None) :: rest -> (Some { gens; mods; target = -1 }, rest)
        | _ -> (None, zs)
      in
      let locals =
        List.filter_map
          (fun (gens, mods, target) ->
            Option.map (fun target -> { gens = List.filter (fun (op, _) -> op <> link) gens; mods; target }) target)
          locals
      in
      (global, Array.of_list locals))

let bag_table s (n, at) = Array.init n (fun i -> (u16 s (at i), u16 s (at i + 2)))

let unpitched = 255
let middle_c = 60
let rom_bit = 0x8000

(* 7.10 asks for the nearest practical value in place of an illegal one.
   2^19 Hz is far above any bank's rate and keeps a voice's step, the rate
   times a ten-octave pitch ratio, inside an OCaml int. *)
let max_rate = 1 lsl 19

let parse_samples s pdta ~points =
  let n, at = records pdta "shdr" 46 in
  if n < 1 then bad "shdr has no terminal record";
  Array.init (n - 1) (fun i ->
      let o = at i in
      let start = u32 s (o + 20) and end_ = u32 s (o + 24) in
      let loop_start = u32 s (o + 28) and loop_end = u32 s (o + 32) in
      let rate = u32 s (o + 36) and root = Char.code s.[o + 40] in
      let correction = String.get_int8 s (o + 41) and kind = u16 s (o + 44) in
      let in_rom = kind land rom_bit <> 0 in
      if (not in_rom) && (start > end_ || end_ > points) then bad "sample %d lies outside smpl" i;
      { s_name = name s o 20; start; end_; loop_start; loop_end;
        rate = (if in_rom then 0 else max 1 (min max_rate rate));
        root = (if root > 127 || root = unpitched then middle_c else root);
        correction })

let parse_exn s =
  if String.length s < 12 || String.sub s 0 4 <> "RIFF" || String.sub s 8 4 <> "sfbk" then
    bad "not a RIFF sfbk file";
  let size = u32 s 4 in
  if size + 8 > String.length s then bad "the RIFF form runs past the file";
  let top = chunks s ~off:12 ~len:(size - 4) in
  let info = match list_chunk s top "INFO" with Some l -> l | None -> bad "no INFO list" in
  (match sub_chunk info "ifil" with
   | Some c when c.len >= 4 && u16 s c.off = 2 -> ()
   | Some c when c.len >= 4 -> bad "SoundFont version %d is not 2" (u16 s c.off)
   | Some _ | None -> bad "no ifil version");
  let sdta = match list_chunk s top "sdta" with Some l -> l | None -> bad "no sdta list" in
  let smpl =
    match sub_chunk sdta "smpl" with Some c -> String.sub s c.off (c.len land lnot 1) | None -> ""
  in
  let pdta = match list_chunk s top "pdta" with Some l -> l | None -> bad "no pdta list" in
  let samples = parse_samples s pdta ~points:(String.length smpl / 2) in
  let usable z = z.target >= 0 in
  let in_ram z = samples.(z.target).rate > 0 in
  (* instruments *)
  let ni, inst_at = records pdta "inst" 22 in
  if ni < 1 then bad "inst has no terminal record";
  let inst_zones =
    zones_of ~what:"instrument" ~link:gen_sample_id ~count:(ni - 1)
      ~bag_of_header:(fun i -> u16 s (inst_at i + 20))
      ~bags:(bag_table s (records pdta "ibag" 4))
      ~gens:(read_gens s (records pdta "igen" 4))
      ~mods:(read_mods s (records pdta "imod" 10))
  in
  let instruments =
    Array.mapi
      (fun i (global, zones) ->
        (* 7.9: a sample past the last one makes the file unsound *)
        Array.iter
          (fun z -> if z.target >= Array.length samples then bad "instrument %d: no sample %d" i z.target)
          zones;
        { global; zones = Array.of_list (List.filter (fun z -> usable z && in_ram z) (Array.to_list zones)) })
      inst_zones
  in
  (* presets *)
  let np, phdr_at = records pdta "phdr" 38 in
  if np < 2 then bad "phdr needs a preset and a terminal record";
  let pre_zones =
    zones_of ~what:"preset" ~link:gen_instrument ~count:(np - 1)
      ~bag_of_header:(fun i -> u16 s (phdr_at i + 24))
      ~bags:(bag_table s (records pdta "pbag" 4))
      ~gens:(read_gens s (records pdta "pgen" 4))
      ~mods:(read_mods s (records pdta "pmod" 10))
  in
  let presets =
    Array.mapi
      (fun i (p_global, zones) ->
        let o = phdr_at i in
        Array.iter (fun z -> if z.target >= Array.length instruments then bad "preset %d: no instrument %d" i z.target) zones;
        { name = name s o 20; program = u16 s (o + 20); bank = u16 s (o + 22); p_global; p_zones = zones })
      pre_zones
  in
  { smpl; presets; instruments; samples }

let parse s =
  match parse_exn s with
  | t -> Ok t
  | exception Bad m -> Error ("SoundFont: " ^ m)
  | exception Invalid_argument _ -> Error "SoundFont: a chunk runs past the file"
