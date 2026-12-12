(* The --midi flag's sound data. See midi_data.mli. *)

type kind = Gm | Mt32

let kinds = [ ("gm", Gm); ("mt32", Mt32) ]

type error =
  | Unreadable of string
  | No_bank of string
  | No_roms of string
  | Several of string list
  | Bad_bank of { file : string; reason : string }
  | Bad_roms of Midi_mt32_rom.error

let bank_extension = ".sf2"

(* control, then PCM; the first pair that is whole is read *)
let rom_pairs = [ ("MT32_CONTROL.ROM", "MT32_PCM.ROM"); ("CM32L_CONTROL.ROM", "CM32L_PCM.ROM") ]

let error_message = function
  | Unreadable reason -> "cannot read " ^ reason
  | No_bank dir -> Printf.sprintf "no %s file in %s" bank_extension dir
  | No_roms dir ->
    Printf.sprintf "no whole ROM pair in %s: want %s" dir
      (String.concat ", or " (List.map (fun (c, p) -> c ^ " and " ^ p) rom_pairs))
  | Several files -> "more than one file for one place: " ^ String.concat ", " files
  | Bad_bank { file; reason } -> Printf.sprintf "%s: %s" file reason
  | Bad_roms e -> Midi_mt32_rom.error_message e

let ( let* ) = Result.bind

(* A name that starts with a dot is hidden: macOS leaves ._bank.sf2
   beside bank.sf2 on a FAT disk, and it is no second bank. Folders do
   not count either. A name the system cannot look at, such as a link to
   nothing, makes the folder unreadable: the message names it. *)
let hidden name = String.length name > 0 && name.[0] = '.'

let entries dir =
  let keep files n =
    let* files = files in
    if hidden n then Ok files
    else
      match Sys.is_regular_file (Filename.concat dir n) with
      | true -> Ok (n :: files)
      | false -> Ok files
      | exception Sys_error reason -> Error (Unreadable reason)
  in
  match Sys.readdir dir with
  | names -> Result.map (List.sort compare) (Array.fold_left keep (Ok []) names)
  | exception Sys_error reason -> Error (Unreadable reason)

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | data -> Ok data
  | exception Sys_error reason -> Error (Unreadable reason)

let same_name a b = String.lowercase_ascii a = String.lowercase_ascii b

(* [None] when the folder has no file of that name *)
let find dir names name =
  match List.filter (same_name name) names with
  | [] -> Ok None
  | [ n ] -> Ok (Some (Filename.concat dir n))
  | several -> Error (Several several)

let bank dir names =
  match List.filter (fun n -> same_name (Filename.extension n) bank_extension) names with
  | [] -> Error (No_bank dir)
  | [ n ] ->
    let file = Filename.concat dir n in
    let* data = read file in
    (match Midi_sf2.parse data with
     | Ok b -> Ok (Midi_synth.General_midi b)
     | Error reason -> Error (Bad_bank { file; reason }))
  | several -> Error (Several several)

let roms ~known dir names =
  let rec first = function
    | [] -> Error (No_roms dir)
    | (control, pcm) :: rest ->
      let* c = find dir names control in
      let* p = find dir names pcm in
      (match (c, p) with
       | Some c, Some p ->
         let* control = read c in
         let* pcm = read p in
         (match Midi_mt32_rom.load ~known ~control ~pcm with
          | Ok rom -> Ok (Midi_synth.Mt32 rom)
          | Error e -> Error (Bad_roms e))
       | Some _, None | None, Some _ | None, None -> first rest)
  in
  first rom_pairs

let load ~known kind ~dir =
  let* names = entries dir in
  match kind with Gm -> bank dir names | Mt32 -> roms ~known dir names

let of_flags ~known ~output_flag ~output kind ~dir =
  match (kind, dir) with
  | None, "" -> Ok None
  | None, _ -> Error "--midi-dir needs --midi gm|mt32"
  | Some _, "" -> Error "--midi needs --midi-dir DIR"
  | Some _, _ when output = "" -> Error ("--midi needs " ^ output_flag ^ ": the module is heard only there")
  | Some k, _ -> (
    match load ~known k ~dir with
    | Ok device -> Ok (Some device)
    | Error e -> Error ("--midi: " ^ error_message e))
