(* A General MIDI sound module playing a SoundFont 2 bank. See
   midi_gm.mli; section numbers are the SoundFont 2.04 specification's. *)

module G = Midi_sf2
module V = Midi_gm_voice
module C = Midi_channel
module P = Midi_parser

let voices = 64

(* A note looks at no more preset zone and instrument zone pairs than
   this, so its work has a bound whatever the bank: the biggest presets
   of real banks pair a few hundred zones. *)
let pairs_per_note = 1 lsl 16
let channel_count = 16
let drum_channel = 9
let drum_bank = 128

(* The sum of the voices is taken down 12 dB so a chord of full voices
   does not clip at once; a General MIDI module's own output stage does
   the same. *)
let headroom_shift = 2

let cc_sustain = 64
let cc_all_sound_off = 120
let cc_reset_all = 121
let cc_all_notes_off = 123
let cc_omni_off = 124 (* 124-127 are channel mode messages: all notes off too *)
let pedal_down = 64

type t = {
  bank : G.t;
  channels : C.t array;
  voice : V.t array;
  mutable notes : int;            (* note-ons so far: a voice's age *)
  mutable master : int;           (* Q30 *)
  sum_left : int ref;
  sum_right : int ref;
  mutable left : int;
  mutable right : int;
}

let create ~rate bank =
  if rate <= 0 then invalid_arg "Midi_gm.create: the rate must be positive";
  { bank; channels = Array.init channel_count (fun _ -> C.create ());
    voice = Array.init voices (fun _ -> V.create bank ~rate); notes = 0; master = Midi_tables.q30;
    sum_left = ref 0; sum_right = ref 0; left = 0; right = 0 }

let left t = t.left
let right t = t.right

let sounding t = Array.fold_left (fun n v -> if V.active v then n + 1 else n) 0 t.voice

let playing t =
  Array.fold_right (fun v acc -> if V.active v then (V.channel v, V.key v) :: acc else acc) t.voice []

let on_channel t ch f = Array.iter (fun v -> if V.active v && V.channel v = ch then f v) t.voice

(* ---------- zones ---------- *)

let holds (r : G.range) v = v >= r.lo && v <= r.hi
let plays (z : G.zone) ~key ~velocity = holds z.keys key && holds z.vels velocity

let set_gens arr (z : G.zone) ~keep = List.iter (fun (g, v) -> if keep g then arr.(g) <- v) z.gens

(* 9.4: instrument generators replace the defaults, global then local;
   preset generators, global then local, add to them. *)
let summed (pg : G.zone option) (pz : G.zone) (ig : G.zone option) (iz : G.zone) =
  let inst = Array.init G.gen_count G.default in
  Option.iter (fun z -> set_gens inst z ~keep:(fun _ -> true)) ig;
  set_gens inst iz ~keep:(fun _ -> true);
  let added = G.preset_level in
  let pre = Array.make G.gen_count 0 in
  Option.iter (fun z -> set_gens pre z ~keep:added) pg;
  set_gens pre pz ~keep:added;
  Array.mapi (fun g v -> v + pre.(g)) inst

let mods_of (z : G.zone option) = match z with Some z -> z.mods | None -> []

let preset_for t ch =
  let c = t.channels.(ch) in
  let program = C.program c in
  if ch = drum_channel then
    match G.find_preset t.bank ~bank:drum_bank ~program with
    | Some p -> Some p
    | None -> G.find_preset t.bank ~bank:drum_bank ~program:0
  else
    match G.find_preset t.bank ~bank:(C.bank c) ~program with
    | Some p -> Some p
    | None -> G.find_preset t.bank ~bank:0 ~program

(* ---------- voices ---------- *)

let free_voice t =
  let best = ref None in
  let better v =
    match !best with
    | None -> true
    | Some b ->
      (match (V.active v, V.active b) with
       | false, true -> true
       | true, false | false, false -> false
       | true, true ->
         (match (V.releasing v, V.releasing b) with
          | true, false -> true
          | false, true -> false
          | true, true -> V.loudness v < V.loudness b || (V.loudness v = V.loudness b && V.order v < V.order b)
          | false, false -> V.order v < V.order b))
  in
  Array.iter (fun v -> if better v then best := Some v) t.voice;
  match !best with Some v -> v | None -> t.voice.(0)

let note_off t ch key =
  let c = t.channels.(ch) in
  on_channel t ch (fun v ->
      if V.key v = key && not (V.releasing v) && not (V.held_by_pedal v) then
        if C.sustained c then V.hold v else V.release v)

let all_notes_off t ch =
  let c = t.channels.(ch) in
  on_channel t ch (fun v -> if not (V.releasing v) then if C.sustained c then V.hold v else V.release v)

let note_on t ch key velocity =
  on_channel t ch (fun v -> if V.key v = key && not (V.releasing v) then V.release v);
  match preset_for t ch with
  | None -> ()
  | Some p ->
    t.notes <- t.notes + 1;
    let started = ref [] in
    let instruments = G.instruments t.bank and samples = G.samples t.bank in
    (* every pair that plays the note starts a voice, up to [voices] of
       them and [pairs_per_note] pairs looked at *)
    let opened = ref 0 and looked = ref 0 in
    let start (pz : G.zone) (inst : G.instrument) (iz : G.zone) =
      let gens = summed p.p_global pz inst.global iz in
      let mods =
        Midi_sf2_mod.preset_list
          (Midi_sf2_mod.instrument_list ~global:(mods_of inst.global) ~local:iz.mods)
          ~global:(mods_of p.p_global) ~local:pz.mods
      in
      let v = free_voice t in
      V.start v { sample = samples.(iz.target); gens; mods; channel = ch; key; velocity; order = t.notes }
        t.channels.(ch);
      incr opened;
      if V.active v then started := v :: !started
    in
    let room () = !opened < voices && !looked < pairs_per_note in
    Array.iter
      (fun (pz : G.zone) ->
        if room () && plays pz ~key ~velocity then begin
          let inst = instruments.(pz.target) in
          Array.iter
            (fun (iz : G.zone) ->
              if room () then begin
                incr looked;
                if plays iz ~key ~velocity then start pz inst iz
              end)
            inst.zones
        end)
      p.p_zones;
    List.iter
      (fun nv ->
        let cls = V.exclusive_class nv in
        if cls <> 0 then
          on_channel t ch (fun v ->
              if V.exclusive_class v = cls && not (List.memq v !started) then V.stop_fast v))
      !started

let control t ch cc value =
  let c = t.channels.(ch) in
  C.control c cc value;
  if cc = cc_all_sound_off then on_channel t ch V.silence
  else if cc = cc_all_notes_off || cc >= cc_omni_off then all_notes_off t ch
  else begin
    if (cc = cc_sustain && value < pedal_down) || cc = cc_reset_all then
      on_channel t ch (fun v -> if V.held_by_pedal v then V.release v);
    on_channel t ch (fun v -> V.update v c)
  end

(* ---------- system exclusive ---------- *)

let universal_non_real_time = 0x7E
let universal_real_time = 0x7F
let general_midi = 0x09
let gm_on = 0x01
let device_control = 0x04
let master_volume = 0x01
let max_14bit = 16383

let sysex t s =
  let b i = if i < String.length s then Char.code s.[i] else -1 in
  if b 0 = universal_non_real_time && b 2 = general_midi && b 3 = gm_on then begin
    Array.iter C.power_on t.channels;
    Array.iter V.silence t.voice;
    t.master <- Midi_tables.q30
  end
  else if b 0 = universal_real_time && b 2 = device_control && b 3 = master_volume && b 5 >= 0 then
    t.master <- ((b 4 lor (b 5 lsl 7)) * Midi_tables.q30) / max_14bit

let event t (e : P.event) =
  match e with
  | Note_on { channel; key; velocity } -> note_on t channel key velocity
  | Note_off { channel; key; _ } -> note_off t channel key
  | Control { channel; controller; value } -> control t channel controller value
  | Program { channel; program } -> C.set_program t.channels.(channel) program
  | Channel_pressure { channel; pressure } ->
    C.set_pressure t.channels.(channel) pressure;
    on_channel t channel (fun v -> V.update v t.channels.(channel))
  | Key_pressure { channel; key; pressure } ->
    C.set_key_pressure t.channels.(channel) ~key pressure;
    on_channel t channel (fun v -> V.update v t.channels.(channel))
  | Pitch_bend { channel; value } ->
    C.set_bend t.channels.(channel) value;
    on_channel t channel (fun v -> V.update v t.channels.(channel))
  | Sysex s -> sysex t s

let render t =
  t.sum_left := 0;
  t.sum_right := 0;
  Array.iter (fun v -> V.render v ~left:t.sum_left ~right:t.sum_right) t.voice;
  let out x = ((x asr headroom_shift) * t.master) asr 30 in
  t.left <- out !(t.sum_left);
  t.right <- out !(t.sum_right)
