(* The nine parts. See midi_mt32_parts.mli. *)

module Mem = Midi_mt32_memory
module N = Midi_mt32_note
module T = Midi_mt32_tables
module Tb = Midi_mt32_timbre
module V = Midi_mt32_voices
module S = Midi_mt32_settings

let rhythm_part = Mem.rhythm_part

type t = { rom : Midi_mt32_rom.t; settings : S.t; voices : V.t }

let create ?settings rom =
  let profile = Midi_mt32_rom.profile rom in
  let settings =
    match settings with
    | None -> S.create profile
    | Some s ->
      if not (Midi_mt32_profile.equal (Mem.profile (S.memory s)) profile) then
        invalid_arg "Midi_mt32_parts.create: the settings are of another control ROM";
      s
  in
  { rom; settings; voices = V.create (S.memory settings) }

let memory t = S.memory t.settings
let settings t = t.settings
let aborting t = V.aborting t.voices
let next t = V.next t.voices
let left t = V.left t.voices
let right t = V.right t.voices
let sounding t = V.sounding t.voices
let notes t ~part = V.notes t.voices ~part

(* Part.cpp:385-404 *)
let key_shift_centre = 24
let lowest_key = 12
let highest_key = 108
let octave = 12

let rec fold k = if k < lowest_key then fold (k + octave) else if k > highest_key then fold (k - octave) else k
let shifted t part key = fold (key + (Mem.patch (memory t) ~part).key_shift - key_shift_centre)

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
        part = S.controls t.settings ~part;
        system = S.system t.settings;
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
let no_drum = 127
let rhythm_bank = 64
let cut_closed = rhythm_bank + 6
let cut_open = rhythm_bank + 7
let open_key = 0
let closed_key = 1

let drum_on t ~key ~velocity =
  let timbres = rhythm_bank + match Midi_mt32_rom.rhythm_timbres t.rom with Thirty -> 30 | Sixty_four -> 64 in
  match Mem.drum (memory t) ~key with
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
    let timbre = Tb.parse (Mem.timbre (memory t) (Mem.bank_m + d.drum_timbre) ~rom_timbres:(Midi_mt32_rom.timbres t.rom)) 0 in
    play t ~part:rhythm_part ~patch:(Mem.patch (memory t) ~part:rhythm_part) ~timbre ~drum:(Some d) ~key ~velocity
  | Some _ | None -> ()

let note_on t ~part ~key ~velocity =
  if part = rhythm_part then drum_on t ~key ~velocity
  else
    let timbre = Tb.parse (Mem.timbre_temp (memory t) ~part ~rom_timbres:(Midi_mt32_rom.timbres t.rom)) 0 in
    play t ~part ~patch:(Mem.patch (memory t) ~part) ~timbre ~drum:None ~key:(shifted t part key) ~velocity

(* Part.cpp:586-604 *)
let note_off t ~part ~key =
  let key = if part = rhythm_part then key else shifted t part key in
  V.note_off t.voices ~part ~key ~pedal:(S.pedal t.settings ~part)

(* What a message asks of the sounding notes *)
let act t = function
  | S.Release_held part -> V.release_held t.voices ~part
  | S.Notes_off { part; pedal } -> V.all_notes_off t.voices ~part ~pedal
  | S.Sound_off part -> V.all_sound_off t.voices ~part
  | S.Stop_all -> V.stop_all t.voices

let control t ~part ~controller ~value = List.iter (act t) (S.control t.settings ~part ~controller ~value)
let program t ~part n = List.iter (act t) (S.program t.settings ~part n)
let bend t ~part value = S.bend t.settings ~part value

let sysex t s =
  let outcome, actions = S.sysex t.settings s in
  List.iter (act t) actions;
  outcome
