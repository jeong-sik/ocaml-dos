(* A SoundFont 2 bank. See midi_sf2.mli. Section numbers are those of the
   SoundFont Technical Specification 2.04. *)

type modulator = { source : int; dest : int; amount : int; amount_source : int; transform : int }
type range = { lo : int; hi : int }
type zone = { gens : (int * int) list; mods : modulator list; target : int; keys : range; vels : range }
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
  file : string;
  smpl_at : int;                (* the offset of [smpl]'s first byte in [file] *)
  points : int;
  presets : preset array;
  instruments : instrument array;
  samples : sample array;
}

let presets t = t.presets
let instruments t = t.instruments
let samples t = t.samples

let points t = t.points
let point t i = if i < 0 || i >= t.points then 0 else String.get_int16_le t.file (t.smpl_at + (2 * i))

(* 7.2: a preset with no zones is ignored *)
let find_preset t ~bank ~program =
  Array.find_opt
    (fun (p : preset) -> p.bank = bank && p.program = program && Array.length p.p_zones > 0)
    t.presets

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
let byte_mask = 0xFF
let word_mask = 0xFFFF
let range_of amount = { lo = amount land byte_mask; hi = (amount lsr 8) land byte_mask }
let all = range_of full_range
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

(* A zone keeps at most this many modulators: what a voice does for each
   controller message is bounded whatever the bank. Real banks hold a
   handful a zone. *)
let mods_per_zone = 64

(* 7.4, 7.8: within a zone, two modulators are the same one when these
   three match; the transform is not part of it (9.5.1's identity across
   zones adds it) *)
module Identity = Map.Make (struct
  type t = int * int * int

  let compare = compare
end)

let identity m = (m.source, m.dest, m.amount_source)

(* A zone's modulators with each identity once, the later of two
   identical ones in the place of the first (7.4, 7.8), then the first
   [mods_per_zone] of them. A balanced map keeps it n log n whatever the
   file holds. *)
let zone_mods ml =
  let place, _ =
    List.fold_left
      (fun (place, n) m ->
        match Identity.find_opt (identity m) place with
        | Some (i, _) -> (Identity.add (identity m) (i, m) place, n)
        | None -> (Identity.add (identity m) (n, m) place, n + 1))
      (Identity.empty, 0) ml
  in
  Identity.fold (fun _ (i, m) acc -> if i < mods_per_zone then (i, m) :: acc else acc) place []
  |> List.sort (fun (i, _) (j, _) -> Int.compare i j)
  |> List.map snd

(* One zone's generators as 7.5 and 7.9 read them: a key range counts
   only as the first generator, a velocity range only as the first or
   right after the key range, and the link generator ends the list (what
   follows it is ignored). Ranges come out of the list; an unknown
   generator is dropped; of two of a kind the first is ignored (7.5,
   7.9), so a zone keeps at most one of each. *)
type read_zone = { r_gens : (int * int) list; r_keys : range option; r_vels : range option; r_target : int option }

let read_zone ~link gl =
  let rec go i keys vels acc = function
    | [] -> { r_gens = List.rev acc; r_keys = keys; r_vels = vels; r_target = None }
    | (op, amount) :: rest ->
      (* a range and the link's index are unsigned; the rest signed *)
      if op = link then { r_gens = List.rev acc; r_keys = keys; r_vels = vels; r_target = Some (amount land word_mask) }
      else if op = gen_key_range then go (i + 1) (if i = 0 then Some (range_of amount) else keys) vels acc rest
      else if op = gen_vel_range then
        let first = i = 0 || (i = 1 && Option.is_some keys) in
        go (i + 1) keys (if first then Some (range_of amount) else vels) acc rest
      else if op >= gen_count then go (i + 1) keys vels acc rest
      else go (i + 1) keys vels ((op, amount) :: acc) rest
  in
  let r = go 0 None None [] gl in
  let last = Array.make gen_count None in
  List.iter (fun (g, v) -> last.(g) <- Some v) r.r_gens;
  { r with r_gens = List.filter_map Fun.id (List.init gen_count (fun g -> Option.map (fun v -> (g, v)) last.(g))) }

(* The zones of [count] headers: header [i] owns bags [bag i] to
   [bag (i + 1)), bag [j] owns generators and modulators from its own
   indices to the next bag's. The terminal header's bag is the last bag,
   and the last bag's indices are the generator and modulator tables'
   terminal records (7.2-7.4, 7.6-7.8). *)
let zones_of ~what ~link ~count ~bag_of_header ~bags ~gens ~mods =
  let nbags = Array.length bags and ngens = Array.length gens and nmods = Array.length mods in
  if nbags = 0 || bag_of_header count <> nbags - 1 then
    bad "%s: the terminal record's bag %d is not the last of %d" what (bag_of_header count) nbags;
  for i = 1 to count do
    if bag_of_header i < bag_of_header (i - 1) then bad "%s bags go backwards at %d" what i
  done;
  let g_end, m_end = bags.(nbags - 1) in
  if g_end <> ngens - 1 || m_end <> nmods - 1 then
    bad "%s: the terminal bag does not point at the terminal generator and modulator" what;
  for j = 1 to nbags - 1 do
    let g, m = bags.(j) and g0, m0 = bags.(j - 1) in
    if g < g0 || m < m0 then bad "%s bag indices go backwards at %d" what j
  done;
  let zone j =
    let g0, m0 = bags.(j) and g1, m1 = bags.(j + 1) in
    (read_zone ~link (Array.to_list (Array.sub gens g0 (g1 - g0))), zone_mods (Array.to_list (Array.sub mods m0 (m1 - m0))))
  in
  Array.init count (fun i ->
      let b0 = bag_of_header i and b1 = bag_of_header (i + 1) in
      let zs = List.init (b1 - b0) (fun k -> zone (b0 + k)) in
      (* the first zone without a link generator is global; any other
         zone without one is ignored (7.3, 7.7) *)
      let global, locals =
        match zs with
        | ({ r_target = None; _ } as z, mods) :: rest -> (Some (z, mods), rest)
        | _ -> (None, zs)
      in
      let or_global own from =
        match (own, from) with
        | Some r, _ -> r
        | None, Some r -> r
        | None, None -> all
      in
      let g_keys = Option.bind global (fun (z, _) -> z.r_keys) in
      let g_vels = Option.bind global (fun (z, _) -> z.r_vels) in
      let locals =
        List.filter_map
          (fun (z, mods) ->
            Option.map
              (fun target ->
                { gens = z.r_gens; mods; target; keys = or_global z.r_keys g_keys; vels = or_global z.r_vels g_vels })
              z.r_target)
          locals
      in
      let global =
        Option.map
          (fun (z, mods) -> { gens = z.r_gens; mods; target = -1; keys = or_global z.r_keys None; vels = or_global z.r_vels None })
          global
      in
      (global, Array.of_list locals))

let bag_table s (n, at) = Array.init n (fun i -> (u16 s (at i), u16 s (at i + 2)))

let middle_c = 60
let rom_bit = 0x8000

(* 7.10 asks for the nearest practical value in place of an illegal one.
   2^19 Hz is far above any bank's rate and keeps a voice's step, the rate
   times a ten-octave pitch ratio, inside an OCaml int. *)
let max_rate = 1 lsl 19

(* The samples, and whether each can be played: not one in ROM (there is
   no ROM here), not one outside [smpl], not one of rate 0 (7.10). A zone
   that plays one that cannot is dropped, not the bank. *)
let parse_samples s pdta ~points =
  let n, at = records pdta "shdr" 46 in
  if n < 1 then bad "shdr has no terminal record";
  let read i =
    let o = at i in
    let start = u32 s (o + 20) and end_ = u32 s (o + 24) in
    let loop_start = u32 s (o + 28) and loop_end = u32 s (o + 32) in
    let rate = u32 s (o + 36) and root = Char.code s.[o + 40] in
    let correction = String.get_int8 s (o + 41) and kind = u16 s (o + 44) in
    let playable = kind land rom_bit = 0 && start <= end_ && end_ <= points && rate > 0 in
    ( { s_name = name s o 20; start; end_; loop_start; loop_end; rate = max 1 (min max_rate rate);
        (* 128-254 are illegal and 255 is unpitched: both play as 60 *)
        root = (if root > 127 then middle_c else root);
        correction },
      playable )
  in
  let both = Array.init (n - 1) read in
  (Array.map fst both, Array.map snd both)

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
  let smpl_at, points = match sub_chunk sdta "smpl" with Some c -> (c.off, c.len / 2) | None -> (0, 0) in
  let pdta = match list_chunk s top "pdta" with Some l -> l | None -> bad "no pdta list" in
  let samples, playable = parse_samples s pdta ~points in
  (* instruments *)
  let ni, inst_at = records pdta "inst" 22 in
  if ni < 2 then bad "inst needs an instrument and a terminal record";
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
        { global; zones = Array.of_list (List.filter (fun z -> playable.(z.target)) (Array.to_list zones)) })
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
  { file = s; smpl_at; points; presets; instruments; samples }

let parse s =
  match parse_exn s with
  | t -> Ok t
  | exception Bad m -> Error ("SoundFont: " ^ m)
  | exception Invalid_argument _ -> Error "SoundFont: a chunk runs past the file"
