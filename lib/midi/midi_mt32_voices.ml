(* The partials and the notes that hold them. See midi_mt32_voices.mli. *)

module P = Midi_mt32_partial

let partial_count = 32
let part_count = Midi_mt32_memory.part_count
let rhythm_part = Midi_mt32_memory.rhythm_part
let melodic_top = 7

type state = Playing | Held | Releasing

type note = {
  part : int;
  key : int;
  sustains : bool;
  mutable state : state;
  mutable held : int list;  (** the partials it holds, by index *)
}

type role = Alone | Ring_first of { mixed : bool } | Ring_second

(* How a sounding partial stands to the other of its pair. A first
   partial forgets its second when that one stops (Partial.cpp:149-151). *)
type link = Single | First_of of { second : int; mixed : bool } | Second_of of int

type voice = { partial : P.t; note : note; mutable link : link }

type t = {
  memory : Midi_mt32_memory.t;
  voices : voice option array;
  mutable free : int list;  (** the stack of stopped partials, top first *)
  notes : note list array;  (** each part's notes in order *)
  counts : int array;  (** partials each part holds *)
  mutable aborting : note option;
  mutable left : int;
  mutable right : int;
}

(* PartialManager.cpp:45: partial 0 on top *)
let create memory =
  {
    memory;
    voices = Array.make partial_count None;
    free = List.init partial_count Fun.id;
    notes = Array.make part_count [];
    counts = Array.make part_count 0;
    aborting = None;
    left = 0;
    right = 0;
  }

let aborting t = Option.is_some t.aborting
let sounding t = partial_count - List.length t.free
let left t = t.left
let right t = t.right
let notes t ~part = List.map (fun n -> (n.key, n.state, n.held)) t.notes.(part)
let is_aborting t n = match t.aborting with Some a -> a == n | None -> false

(* Partial.cpp:132-157, Poly.cpp:173-188, Part.cpp:636-644: the first
   partial of a ring pair takes its second with it *)
let rec stop t i =
  match t.voices.(i) with
  | None -> ()
  | Some v ->
    t.voices.(i) <- None;
    t.free <- i :: t.free;
    let n = v.note in
    n.held <- List.filter (( <> ) i) n.held;
    t.counts.(n.part) <- t.counts.(n.part) - 1;
    if n.held = [] then begin
      if is_aborting t n then t.aborting <- None;
      t.notes.(n.part) <- List.filter (fun m -> m != n) t.notes.(n.part)
    end;
    (match v.link with
     | Single -> ()
     | First_of { second; _ } -> stop t second
     | Second_of first -> (
       match t.voices.(first) with Some f -> f.link <- Single | None -> ()))

let stop_all t =
  for i = 0 to partial_count - 1 do
    stop t i
  done

let each_partial t n f = List.iter (fun i -> Option.iter (fun v -> f v.partial) t.voices.(i)) n.held

(* Poly.cpp:97-125 *)
let decay t n =
  match n.state with
  | Releasing -> ()
  | Playing | Held ->
    n.state <- Releasing;
    each_partial t n P.start_decay

let abort t n =
  if aborting t then false
  else begin
    each_partial t n P.start_abort;
    t.aborting <- Some n;
    true
  end

(* Poly.cpp:73-89 *)
let release t n ~pedal =
  match n.state with
  | Releasing -> false
  | Held when pedal -> false
  | Playing when pedal ->
    n.state <- Held;
    true
  | Held | Playing ->
    decay t n;
    true

(* Part.cpp:558-610 *)
let note_off t ~part ~key ~pedal =
  let pedal = pedal && key <> 0 in
  ignore (List.exists (fun n -> n.key = key && (n.sustains || key = 0) && release t n ~pedal) t.notes.(part))

let all_notes_off t ~part ~pedal = List.iter (fun n -> if n.sustains then ignore (release t n ~pedal)) t.notes.(part)
let all_sound_off t ~part = List.iter (decay t) t.notes.(part)
let release_held t ~part = List.iter (fun n -> if n.state = Held then decay t n) t.notes.(part)

(* Part.cpp:462-492: each aborts the first note it finds, or nothing *)
let abort_first t part found = match List.find_opt found t.notes.(part) with Some n -> abort t n | None -> false
let abort_prefer_held t part = abort_first t part (fun n -> n.state = Held) || abort_first t part (fun _ -> true)
let over_reserve t part = t.counts.(part) > Midi_mt32_memory.reserve t.memory ~part

(* PartialManager.cpp:129-167: parts 7 down to [lowest]; the rhythm part
   comes below part 0 *)
let abort_over_reserve t ~lowest ~with_rhythm abort_in =
  let rec go p =
    p >= lowest && ((over_reserve t p && abort_in p) || go (p - 1))
  in
  go melodic_top || (with_rhythm && over_reserve t rhythm_part && abort_in rhythm_part)

let free_count t = List.length t.free
let room t needed = aborting t || free_count t >= needed
let rec until_room t needed cut = cut () && (room t needed || until_room t needed cut)

let non_releasing t part =
  List.fold_left (fun a n -> if n.state = Releasing then a else a + List.length n.held) 0 t.notes.(part)

(* PartialManager.cpp:233-305 *)
let free_partials t ~needed ~part ~assign_mode =
  let reserve = Midi_mt32_memory.reserve t.memory ~part in
  let held_first p = abort_prefer_held t p in
  free_count t >= needed
  || until_room t needed (fun () ->
      abort_over_reserve t ~lowest:0 ~with_rhythm:false (fun p -> abort_first t p (fun n -> n.state = Releasing)))
  ||
  if non_releasing t part + needed > reserve then
    assign_mode land 1 = 0
    && (until_room t needed (fun () ->
            let rhythm = part = rhythm_part in
            abort_over_reserve t ~lowest:(if rhythm then 0 else part) ~with_rhythm:rhythm held_first)
       || (needed <= reserve && until_room t needed (fun () -> held_first part)))
  else
    until_room t needed (fun () -> abort_over_reserve t ~lowest:0 ~with_rhythm:true held_first)
    || until_room t needed (fun () -> held_first part)

let pop t =
  match t.free with
  | i :: rest ->
    t.free <- rest;
    i
  | [] -> invalid_arg "Midi_mt32_voices: no free partial"

(* Part.cpp:494-556 *)
let play t ~part ~key ~sustains ~assign_mode ~plays start =
  let needed = Array.fold_left (fun a p -> if p then a + 1 else a) 0 plays in
  let same_key_cut = assign_mode land 2 = 0 in
  if needed > 0 && not (aborting t) then begin
    if same_key_cut then ignore (abort_first t part (fun n -> n.key = key));
    if (not (aborting t)) && free_partials t ~needed ~part ~assign_mode && not (aborting t) then begin
      let n = { part; key; sustains; state = Playing; held = [] } in
      t.notes.(part) <- (if assign_mode land 1 = 1 then n :: t.notes.(part) else t.notes.(part) @ [ n ]);
      let got = Array.map (fun p -> if p then Some (pop t) else None) plays in
      n.held <- List.filter_map Fun.id (Array.to_list got);
      t.counts.(part) <- t.counts.(part) + needed;
      Array.iteri
        (fun x slot ->
          Option.iter
            (fun index ->
              let partial, role = start x ~index in
              let other = got.(x lxor 1) in
              let link =
                match (role, other) with
                | Ring_first { mixed }, Some second -> First_of { second; mixed }
                | Ring_second, Some first -> Second_of first
                | (Alone | Ring_first _ | Ring_second), _ -> Single
              in
              t.voices.(index) <- Some { partial; note = n; link })
            slot)
        got
    end
  end

(* Partial.cpp:365-397 and LA32WaveGenerator.cpp:432-456: a first
   partial is checked before its sample, its ring second after *)
let step t i v =
  if not (P.sounding v.partial) then begin
    stop t i;
    None
  end
  else
    let s = P.next v.partial in
    match v.link with
    | Single | Second_of _ -> Some s
    | First_of { second; mixed } -> (
      match t.voices.(second) with
      | None -> Some s
      | Some w ->
        let r = P.next w.partial in
        if P.sounding w.partial then Some (if mixed then s + Midi_mt32_wave.ring s r else Midi_mt32_wave.ring s r)
        else begin
          stop t second;
          if mixed then Some s
          else begin
            stop t i;
            None
          end
        end)

let next t =
  let l = ref 0 and r = ref 0 in
  for i = 0 to partial_count - 1 do
    match t.voices.(i) with
    | Some ({ link = Single | First_of _; _ } as v) -> (
      match step t i v with
      | Some s ->
        l := !l + P.left v.partial s;
        r := !r + P.right v.partial s
      | None -> ())
    | Some { link = Second_of _; _ } | None -> ()
  done;
  t.left <- !l;
  t.right <- !r
