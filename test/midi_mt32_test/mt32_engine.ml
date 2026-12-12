(* What the partial, voice and part tests share: an engine on the test
   ROM whose timbres and settings are written by SysEx as a game would,
   and ways to look at it. *)

open Mt32_fixture
module Parts = Midi_mt32_parts
module B = Mt32_timbre_builder

let rom = lazy (Mt32_rom_builder.rom ())

let open_drums =
  lazy
    (Mt32_rom_builder.wide_rom
       ~edit:(fun b -> Bytes.set_uint8 b Mt32_rom_builder.wide_map.rhythm_max 127)
       ())

let write p a data = ignore (Parts.sysex p (Mt32_memory_test.dt1 a data))
let codes s = List.init (String.length s) (fun i -> Char.code s.[i])
let patch_temp = 0x030000
let rhythm_setup = 0x030110
let timbre_temp = 0x040000
let timbre_memory = 0x080000
let system = 0x100000
let patch_size = 16
let reserve_cell = 4
let assign_cell = 5
let key_shift_cell = 2

(* B.bytes with fields for single partials on top *)
let timbre ?structure ?plays ?sustains ?(each = fun (_ : int) -> []) fields =
  let b = Bytes.of_string (B.bytes ?structure ?plays ?sustains fields) in
  for x = 0 to 3 do
    List.iter (fun (o, v) -> Bytes.set_uint8 b (14 + (x * Midi_mt32_timbre.partial_size) + o) v) (each x)
  done;
  Bytes.to_string b

let set_timbre p ~part s = write p (address timbre_temp (part * Midi_mt32_timbre.size)) (codes s)
let set_patch p ~part cell v = write p (address patch_temp ((part * patch_size) + cell)) [ v ]
let set_reserve p l = write p (address system reserve_cell) l

(* An engine whose parts 0-2 play [s]: by default partial 1 alone *)
let engine ?(rom = rom) ?(s = timbre ~plays:1 []) () =
  let p = Parts.create (Lazy.force rom) in
  List.iter (fun part -> set_timbre p ~part s) [ 0; 1; 2 ];
  p

let show p part =
  String.concat " "
    (List.map
       (fun (key, (state : Midi_mt32_voices.state), held) ->
         Printf.sprintf "%d%c%s" key
           (match state with Playing -> 'p' | Held -> 'h' | Releasing -> 'r')
           (String.concat "," (List.map string_of_int held)))
       (Parts.notes p ~part))

let run p n =
  for _ = 1 to n do
    Parts.next p
  done

(* the largest left and right values over [n] samples *)
let peaks p n =
  let l = ref 0 and r = ref 0 in
  for _ = 1 to n do
    Parts.next p;
    l := max !l (abs (Parts.left p));
    r := max !r (abs (Parts.right p))
  done;
  (!l, !r)

let samples p n =
  List.init n (fun _ ->
      Parts.next p;
      (Parts.left p, Parts.right p))

let until p f = calls_until ~limit:100_000 (fun () -> Parts.next p) (fun () -> f p)
let on p ?(part = 0) ?(velocity = 100) key = Parts.note_on p ~part ~key ~velocity
let off p ?(part = 0) key = Parts.note_off p ~part ~key
let cc p ?(part = 0) controller value = Parts.control p ~part ~controller ~value
