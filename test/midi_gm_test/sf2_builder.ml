(* A SoundFont 2 file built in memory, small enough to read in a test:
   samples, instruments and presets with their zones, generators and
   modulators. The layout follows the SoundFont 2.04 specification's
   chapters 4-7. *)

type sample = {
  points : int array;
  rate : int;
  root : int;
  loop : int * int;   (* loop start and end, relative to the sample's start *)
  correction : int;   (* cents *)
  kind : int;         (* sfSampleType: 1 mono; bit 15 a sample in ROM *)
  place : (int * int) option;
      (* a start and an end written in place of the sample's own, relative
         to its start: to place it outside smpl *)
}

let sample ?(rate = 44100) ?(root = 60) ?(loop = (0, 0)) ?(correction = 0) ?(kind = 1) ?place points =
  { points; rate; root; loop; correction; kind; place }

(* sfModSrcOper, sfModDestOper, modAmount, sfModAmtSrcOper, sfModTransOper *)
type modulator = { src : int; dest : int; amount : int; amount_src : int; transform : int }

let modulator ?(amount_src = 0) ?(transform = 0) src dest amount = { src; dest; amount; amount_src; transform }

type zone = {
  gens : (int * int) list;     (* in this order *)
  mods : modulator list;
  link : int option;           (* the instrument or sample; none in a global zone *)
  after : (int * int) list;    (* generators written after the link *)
}

let zone ?(gens = []) ?(mods = []) ?(after = []) target = { gens; mods; link = Some target; after }
let global ?(gens = []) ?(mods = []) () = { gens; mods; link = None; after = [] }

type inst = { i_global : zone option; i_zones : zone list }
type preset = { bank : int; program : int; p_global : zone option; p_zones : zone list }

let chunk id body =
  let b = Buffer.create (8 + String.length body) in
  Buffer.add_string b id;
  Buffer.add_int32_le b (Int32.of_int (String.length body));
  Buffer.add_string b body;
  if String.length body land 1 = 1 then Buffer.add_char b '\000';
  Buffer.contents b

let list_chunk kind subs = chunk "LIST" (kind ^ String.concat "" subs)
let name20 s = s ^ String.make (20 - String.length s) '\000'

let u16 b v = Buffer.add_uint16_le b (v land 0xFFFF)
let u32 b v = Buffer.add_int32_le b (Int32.of_int v)

let table f items =
  let b = Buffer.create 64 in
  List.iter (f b) items;
  Buffer.contents b

let mod_record b m =
  u16 b m.src;
  u16 b m.dest;
  u16 b m.amount;
  u16 b m.amount_src;
  u16 b m.transform

(* The zones of a list of headers: bags, generators (the link generator
   after the zone's own, then [after]), modulators, each table with its
   terminal record. *)
let zone_tables ~link headers =
  let bags = Buffer.create 64 and gens = Buffer.create 64 and mods = Buffer.create 64 in
  let ngen = ref 0 and nmod = ref 0 and nbag = ref 0 in
  let gen (g, v) =
    u16 gens g;
    u16 gens v;
    incr ngen
  in
  let header_bags =
    List.map
      (fun (glob, zones) ->
        let first = !nbag in
        let add z =
          u16 bags !ngen;
          u16 bags !nmod;
          incr nbag;
          List.iter gen z.gens;
          Option.iter (fun target -> gen (link, target)) z.link;
          List.iter gen z.after;
          List.iter (fun m -> mod_record mods m; incr nmod) z.mods
        in
        Option.iter add glob;
        List.iter add zones;
        first)
      headers
  in
  u16 bags !ngen;
  u16 bags !nmod;
  gen (0, 0);
  mod_record mods { src = 0; dest = 0; amount = 0; amount_src = 0; transform = 0 };
  (header_bags, !nbag, Buffer.contents bags, Buffer.contents gens, Buffer.contents mods)

let pad = 46

let build ?(version = 2) (samples : sample list) (insts : inst list) (presets : preset list) =
  let smpl = Buffer.create 4096 in
  let headers =
    List.mapi
      (fun i s ->
        let start = Buffer.length smpl / 2 in
        Array.iter (fun p -> Buffer.add_int16_le smpl p) s.points;
        for _ = 1 to pad do Buffer.add_int16_le smpl 0 done;
        let first, stop =
          match s.place with Some (a, b) -> (start + a, start + b) | None -> (start, start + Array.length s.points)
        in
        let ls, le = s.loop in
        (Printf.sprintf "s%d" i, first, stop, start + ls, start + le, s))
      samples
  in
  let shdr =
    table
      (fun b (n, start, stop, ls, le, s) ->
        Buffer.add_string b (name20 n);
        u32 b start; u32 b stop; u32 b ls; u32 b le; u32 b s.rate;
        Buffer.add_char b (Char.chr s.root);
        Buffer.add_char b (Char.chr (s.correction land 0xFF));
        u16 b 0;
        u16 b s.kind)
      headers
    ^ name20 "EOS" ^ String.make 26 '\000'
  in
  let ibag_of, nibag, ibag, igen, imod =
    zone_tables ~link:53 (List.map (fun i -> (i.i_global, i.i_zones)) insts)
  in
  let inst =
    table (fun b (i, bag) -> Buffer.add_string b (name20 (Printf.sprintf "i%d" i)); u16 b bag)
      (List.mapi (fun i bag -> (i, bag)) ibag_of)
    ^ name20 "EOI" ^ table (fun b v -> u16 b v) [ nibag ]
  in
  let pbag_of, npbag, pbag, pgen, pmod =
    zone_tables ~link:41 (List.map (fun p -> (p.p_global, p.p_zones)) presets)
  in
  let phdr =
    table
      (fun b (p, bag) ->
        Buffer.add_string b (name20 "p");
        u16 b p.program; u16 b p.bank; u16 b bag; u32 b 0; u32 b 0; u32 b 0)
      (List.combine presets pbag_of)
    ^ name20 "EOP" ^ table (fun b v -> u16 b v) [ 0; 0; npbag ] ^ String.make 12 '\000'
  in
  let info = list_chunk "INFO" [ chunk "ifil" (table (fun b v -> u16 b v) [ version; 4 ]) ] in
  let sdta = list_chunk "sdta" [ chunk "smpl" (Buffer.contents smpl) ] in
  let pdta =
    list_chunk "pdta"
      [ chunk "phdr" phdr; chunk "pbag" pbag; chunk "pmod" pmod; chunk "pgen" pgen;
        chunk "inst" inst; chunk "ibag" ibag; chunk "imod" imod; chunk "igen" igen;
        chunk "shdr" shdr ]
  in
  chunk "RIFF" ("sfbk" ^ info ^ sdta ^ pdta)

(* The body of the first chunk named [id] as an offset and a length,
   looking into RIFF and LIST chunks. *)
let find_chunk file id =
  let rec walk o stop =
    if o + 8 > stop then None
    else
      let cid = String.sub file o 4 and n = Int32.to_int (String.get_int32_le file (o + 4)) in
      if cid = id then Some (o + 8, n)
      else
        let inner = if cid = "RIFF" || cid = "LIST" then walk (o + 12) (o + 8 + n) else None in
        match inner with Some _ -> inner | None -> walk (o + 8 + n + (n land 1)) stop
  in
  match walk 0 (String.length file) with Some c -> c | None -> invalid_arg ("no chunk " ^ id)

(* [file] with the 16-bit word [off] bytes into record [i] of table [id]
   (records of [size] bytes; a negative [i] counts from the end) set to
   [v] *)
let patch file id ~size ~record ~off v =
  let at, len = find_chunk file id in
  let i = if record < 0 then (len / size) + record else record in
  let b = Bytes.of_string file in
  Bytes.set_uint16_le b (at + (i * size) + off) v;
  Bytes.to_string b

(* A sine of [period] points, [cycles] times over, peak [amp], from the
   synthesizer's own integer sine so the bank is the same on every host. *)
let sine ~period ~cycles ~amp =
  Array.init (period * cycles) (fun i ->
      (amp * Midi_tables.sin_q30 (i mod period * Midi_tables.turn / period)) asr 30)
