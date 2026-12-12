(* The nine parts. See midi_mt32_parts.mli. *)

module Mem = Midi_mt32_memory
module N = Midi_mt32_note
module T = Midi_mt32_tables
module Tb = Midi_mt32_timbre
module V = Midi_mt32_voices

let part_count = 9
let rhythm_part = 8

type part = {
  controls : N.part;
  mutable pedal : bool;
  mutable rpn : int;  (** the chosen RPN, MSB and LSB *)
  mutable nrpn : bool;
}

type t = { rom : Midi_mt32_rom.t; memory : Mem.t; voices : V.t; system : N.system; parts : part array }

(* Part.cpp:63-75, 151-155. Munt leaves the NRPN flag unset at power-on;
   here it starts clear. *)
let no_rpn = 0xFFFF
let full_expression = 100

let fresh () =
  { controls = { N.volume = 0; expression = full_expression; modulation = 0; bend = 0 }; pedal = false; rpn = no_rpn; nrpn = false }

(* The device reads these from memory as it plays; the notes read them
   here, so every write to memory is followed by this. *)
let sync t =
  t.system.master_volume <- Mem.master_volume t.memory;
  t.system.master_tune <- Mem.master_tune t.memory;
  Array.iteri (fun p part -> part.controls.volume <- (Mem.patch t.memory ~part:p).level) t.parts

let create rom =
  let memory = Mem.create rom in
  let t =
    {
      rom;
      memory;
      voices = V.create memory;
      system = { N.master_volume = 0; master_tune = 0 };
      parts = Array.init part_count (fun _ -> fresh ());
    }
  in
  sync t;
  t

let memory t = t.memory
let aborting t = V.aborting t.voices
let next t = V.next t.voices
let left t = V.left t.voices
let right t = V.right t.voices
let sounding t = V.sounding t.voices
let notes t ~part = V.notes t.voices ~part

(* Part.cpp:118-130 *)
let set_pedal t p pressed =
  let part = t.parts.(p) in
  if part.pedal && not pressed then begin
    part.pedal <- false;
    V.release_held t.voices ~part:p
  end
  else part.pedal <- pressed

(* Part.cpp:144-150 *)
let reset_controllers t p =
  let c = t.parts.(p).controls in
  c.modulation <- 0;
  c.expression <- full_expression;
  c.bend <- 0;
  set_pedal t p false

(* Part.cpp:385-404 *)
let key_shift_centre = 24
let lowest_key = 12
let highest_key = 108
let octave = 12

let rec fold k = if k < lowest_key then fold (k + octave) else if k > highest_key then fold (k - octave) else k
let shifted t part key = fold (key + (Mem.patch t.memory ~part).key_shift - key_shift_centre)

(* Partial.cpp:169-183: a split pair pans each partial to one side of
   the setting; otherwise the low bit is dropped ("CONFIRMED by Mok") *)
let split_scale = 2
let pan_even = 0x0E

let pan ~(mix : Tb.mix) ~second setting =
  match mix with
  | Split -> split_scale * if second then T.pan_slave setting else T.pan_master setting
  | Sum | Ring | Ring_and_first -> setting land pan_even

(* Partial.cpp:213-219: past 128 waves a waveform above 1 reads the
   second bank *)
let bank_waves = 128

let pcm_wave t (p : Tb.partial) =
  Midi_mt32_rom.wave t.rom (p.wg.pcm_wave + if Midi_mt32_rom.waves t.rom > bank_waves && p.wg.waveform > 1 then bank_waves else 0)

(* Part.cpp:494-556 and Partial.cpp:159-257 *)
let play t ~part ~(patch : Mem.patch) ~(timbre : Tb.t) ~(drum : Mem.drum option) ~key ~velocity =
  let pair x = if x < 2 then fst timbre.pairs else snd timbre.pairs in
  (* The waves are looked up before any partial is taken, so that a wave
     the ROM lacks raises with nothing changed. *)
  let pcms =
    Array.init (Array.length timbre.plays) (fun x ->
        let s = pair x in
        let is_pcm = if x land 1 = 1 then s.second_pcm else s.first_pcm in
        if timbre.plays.(x) && is_pcm then Some (pcm_wave t timbre.partials.(x)) else None)
  in
  let start x ~index =
    let s = pair x in
    let second = x land 1 = 1 in
    let partial = timbre.partials.(x) in
    let pcm = pcms.(x) in
    let ring = match s.mix with Ring | Ring_and_first -> timbre.plays.(x lxor 1) | Sum | Split -> false in
    let note =
      {
        N.key;
        velocity;
        sustains = timbre.sustains;
        partial;
        pcm;
        rhythm_level = Option.map (fun (d : Mem.drum) -> d.drum_level) drum;
        ring_slave = ring && second;
        fine_tune = patch.fine_tune;
        part = t.parts.(part).controls;
        system = t.system;
      }
    in
    let setting = match drum with Some d -> d.drum_pan | None -> patch.pan in
    let role =
      match (ring, second, s.mix) with
      | false, _, _ -> V.Alone
      | true, true, _ -> V.Ring_second
      | true, false, mix -> V.Ring_first { mixed = (match mix with Ring_and_first -> true | Ring | Sum | Split -> false) }
    in
    (Midi_mt32_partial.start ~index t.rom note ~pan:(pan ~mix:s.mix ~second setting), role)
  in
  V.play t.voices ~part ~key ~sustains:timbre.sustains ~assign_mode:patch.assign_mode ~plays:timbre.plays start

(* Part.cpp:406-445 *)
let first_drum_key = 24
let last_drum_key = 108
let no_drum = 127
let rhythm_bank = 64
let bank_m = 128 (* a setup timbre n is timbre 128 + n: bank M, then the rhythm bank *)
let cut_closed = rhythm_bank + 6
let cut_open = rhythm_bank + 7
let open_key = 0
let closed_key = 1

let drum_on t ~key ~velocity =
  let timbres = rhythm_bank + match Midi_mt32_rom.rhythm_timbres t.rom with Thirty -> 30 | Sixty_four -> 64 in
  let d = if key >= first_drum_key && key <= last_drum_key then Some (Mem.drum t.memory ~key) else None in
  match d with
  | Some d when d.drum_timbre <> no_drum && d.drum_timbre < timbres ->
    let cut () = V.note_off t.voices ~part:rhythm_part ~key:open_key ~pedal:false in
    let key =
      if d.drum_timbre = cut_closed then begin
        cut ();
        closed_key
      end
      else if d.drum_timbre = cut_open then begin
        cut ();
        open_key
      end
      else key
    in
    let timbre = Tb.parse (Mem.timbre t.memory (bank_m + d.drum_timbre)) 0 in
    play t ~part:rhythm_part ~patch:(Mem.patch t.memory ~part:rhythm_part) ~timbre ~drum:(Some d) ~key ~velocity
  | Some _ | None -> ()

let note_on t ~part ~key ~velocity =
  if part = rhythm_part then drum_on t ~key ~velocity
  else
    let timbre = Tb.parse (Mem.timbre_temp t.memory ~part) 0 in
    play t ~part ~patch:(Mem.patch t.memory ~part) ~timbre ~drum:None ~key:(shifted t part key) ~velocity

(* Part.cpp:586-604 *)
let note_off t ~part ~key =
  let key = if part = rhythm_part then key else shifted t part key in
  V.note_off t.voices ~part ~key ~pedal:t.parts.(part).pedal

type controller =
  | Modulation
  | Data_entry
  | Volume
  | Pan
  | Expression
  | Hold
  | Nrpn
  | Rpn_lsb
  | Rpn_msb
  | Reset_controllers
  | All_notes_off
  | Mode

(* Synth.cpp:1241-1300 *)
let controller = function
  | 1 -> Some Modulation
  | 6 -> Some Data_entry
  | 7 -> Some Volume
  | 10 -> Some Pan
  | 11 -> Some Expression
  | 64 -> Some Hold
  | 98 | 99 -> Some Nrpn
  | 100 -> Some Rpn_lsb
  | 101 -> Some Rpn_msb
  | 121 -> Some Reset_controllers
  | 123 -> Some All_notes_off
  | 124 | 125 | 126 | 127 -> Some Mode
  | _ -> None

(* Part.cpp:89-117, 327-378 *)
let bender_rpn = 0
let max_bender_range = 24
let midi_top = 127
let percent = 100
let pan_numerator = 8
let pan_denominator = 68
let pedal_down = 64
let byte_bits = 8
let low_byte = 0xFF

let control t ~part ~controller:number ~value =
  let p = t.parts.(part) in
  match controller number with
  | None -> ()
  | Some Modulation -> p.controls.modulation <- value
  | Some Data_entry ->
    if (not p.nrpn) && p.rpn = bender_rpn then Mem.set t.memory ~part Bender_range (min value max_bender_range)
  | Some Volume ->
    let level = value * percent / midi_top in
    Mem.set t.memory ~part Level level;
    p.controls.volume <- level
  | Some Pan -> Mem.set t.memory ~part Pan (value * pan_numerator / pan_denominator)
  | Some Expression -> p.controls.expression <- value * percent / midi_top
  | Some Hold -> set_pedal t part (value >= pedal_down)
  | Some Nrpn -> p.nrpn <- true
  | Some Rpn_lsb ->
    p.nrpn <- false;
    p.rpn <- (p.rpn land (low_byte lsl byte_bits)) lor value
  | Some Rpn_msb ->
    p.nrpn <- false;
    p.rpn <- (p.rpn land low_byte) lor (value lsl byte_bits)
  | Some Reset_controllers -> reset_controllers t part
  | Some All_notes_off -> V.all_notes_off t.voices ~part ~pedal:p.pedal
  | Some Mode ->
    set_pedal t part false;
    V.all_notes_off t.voices ~part ~pedal:false

(* Part.cpp:131-134, 244 *)
let bend_centre = 8192
let bend_bits = 14
let bend_semitone = 683

let bend t ~part value =
  t.parts.(part).controls.bend <-
    ((value - bend_centre) * (Mem.patch t.memory ~part).bender_range * bend_semitone) asr bend_bits

(* Part.cpp:214-218 (Synth.cpp:1748-1758 for a patch temp write) and
   Synth.cpp:2040-2046 *)
let apply t = function
  | Mem.Timbre_reloaded p ->
    t.parts.(p).pedal <- false;
    V.all_sound_off t.voices ~part:p
  | Mem.Assignment_touched p ->
    V.all_sound_off t.voices ~part:p;
    reset_controllers t p

let program t ~part n = List.iter (apply t) (Mem.program t.memory ~part n)

(* Synth.cpp:2083-2101 *)
let reset t =
  V.stop_all t.voices;
  Array.iteri
    (fun p part ->
      reset_controllers t p;
      part.rpn <- no_rpn)
    t.parts

let sysex t s =
  let outcome = Mem.sysex t.memory s in
  (match outcome with
   | Reset -> reset t
   | Written { changes; _ } -> List.iter (apply t) changes
   | Ignored | Bad_checksum | Other_command _ -> ());
  sync t;
  outcome
