(* A SoundFont 2 file built in memory, small enough to read in a test:
   samples, one instrument per sample, presets that play them. The layout
   follows the SoundFont 2.04 specification's chapters 4-7. *)

type sample = {
  points : int array;
  rate : int;
  root : int;
  loop : int * int;   (* loop start and end, relative to the sample's start *)
}

type zone = { gens : (int * int) list; target : int }
type inst = { i_global : (int * int) list option; i_zones : zone list }
type preset = { bank : int; program : int; p_global : (int * int) list option; p_zones : zone list }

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

(* zones of a list of headers: bags, generators (with the link generator
   last), modulators (none) *)
let bags_and_gens ~link headers =
  let bags = Buffer.create 64 and gens = Buffer.create 64 in
  let ngen = ref 0 and nbag = ref 0 in
  let header_bags =
    List.map
      (fun (global, zones) ->
        let first = !nbag in
        let add gl =
          u16 bags !ngen;
          u16 bags 0;
          incr nbag;
          List.iter (fun (g, v) -> u16 gens g; u16 gens v; incr ngen) gl
        in
        Option.iter add global;
        List.iter (fun z -> add (z.gens @ [ (link, z.target) ])) zones;
        first)
      headers
  in
  (* terminal bag and generator *)
  u16 bags !ngen;
  u16 bags 0;
  u16 gens 0;
  u16 gens 0;
  (header_bags, !nbag, Buffer.contents bags, Buffer.contents gens)

let terminal_mod = String.make 10 '\000'

let build ?(version = 2) (samples : sample list) (insts : inst list) (presets : preset list) =
  let pad = 46 in
  let smpl = Buffer.create 4096 in
  let headers =
    List.mapi
      (fun i s ->
        let start = Buffer.length smpl / 2 in
        Array.iter (fun p -> Buffer.add_int16_le smpl p) s.points;
        for _ = 1 to pad do Buffer.add_int16_le smpl 0 done;
        let ls, le = s.loop in
        (Printf.sprintf "s%d" i, start, start + Array.length s.points, start + ls, start + le, s))
      samples
  in
  let shdr =
    table
      (fun b (n, start, stop, ls, le, s) ->
        Buffer.add_string b (name20 n);
        u32 b start; u32 b stop; u32 b ls; u32 b le; u32 b s.rate;
        Buffer.add_char b (Char.chr s.root);
        Buffer.add_char b '\000';
        u16 b 0;
        u16 b 1)
      headers
    ^ name20 "EOS" ^ String.make 26 '\000'
  in
  let ibag_of, nibag, ibag, igen =
    bags_and_gens ~link:53 (List.map (fun i -> (i.i_global, i.i_zones)) insts)
  in
  let inst =
    table (fun b (i, bag) -> Buffer.add_string b (name20 (Printf.sprintf "i%d" i)); u16 b bag)
      (List.mapi (fun i bag -> (i, bag)) ibag_of)
    ^ name20 "EOI" ^ table (fun b v -> u16 b v) [ nibag ]
  in
  let pbag_of, npbag, pbag, pgen =
    bags_and_gens ~link:41 (List.map (fun p -> (p.p_global, p.p_zones)) presets)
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
      [ chunk "phdr" phdr; chunk "pbag" pbag; chunk "pmod" terminal_mod; chunk "pgen" pgen;
        chunk "inst" inst; chunk "ibag" ibag; chunk "imod" terminal_mod; chunk "igen" igen;
        chunk "shdr" shdr ]
  in
  chunk "RIFF" ("sfbk" ^ info ^ sdta ^ pdta)

(* A sine of [period] points, [cycles] times over, peak [amp], from the
   synthesizer's own integer sine so the bank is the same on every host. *)
let sine ~period ~cycles ~amp =
  Array.init (period * cycles) (fun i ->
      (amp * Midi_tables.sin_q30 (i mod period * Midi_tables.turn / period)) asr 30)
