(* RFC 0009 「음원 데이터 찾기」: the --midi flags' folder search, over
   folders the test writes: one .sf2, an MT-32 pair, a CM-32L pair, names
   in any case; and what is refused. *)

let failed = ref 0

let check name ok =
  if not ok then begin
    incr failed;
    Printf.eprintf "FAIL %s\n%!" name
  end

module D = Midi_data
module R = Mt32_rom_builder
module B = Sf2_builder

let sf2 =
  B.build
    [ B.sample (Array.make 200 1000) ]
    [ { B.i_global = None; i_zones = [ B.zone 0 ] } ]
    [ { B.bank = 0; program = 0; p_global = None; p_zones = [ B.zone 0 ] } ]

let mt32_control = R.control ()
let mt32_pcm = R.pcm ()
let cm32l_control = R.control ~map:R.wide_map ()
let cm32l_pcm = R.pcm ~bytes:R.wide_pcm_bytes ()
let mt32_known = R.known_of ~control:mt32_control ~pcm:mt32_pcm ()

let cm32l_known =
  R.known_of ~model:Midi_mt32_rom.Cm32l ~pcm_model:Midi_mt32_rom.Cm32l ~map:R.wide_map ~control:cm32l_control
    ~pcm:cm32l_pcm ()

let known : Midi_mt32_rom.known =
  { controls = mt32_known.controls @ cm32l_known.controls; pcms = mt32_known.pcms @ cm32l_known.pcms }

let mt32_pair = [ ("MT32_CONTROL.ROM", mt32_control); ("MT32_PCM.ROM", mt32_pcm) ]
let cm32l_pair = [ ("CM32L_CONTROL.ROM", cm32l_control); ("CM32L_PCM.ROM", cm32l_pcm) ]

(* [f] on a new folder holding [files], removed after *)
let with_folder files f =
  let dir = Filename.temp_dir "midi_data_test" "" in
  List.iter
    (fun (name, data) -> Out_channel.with_open_bin (Filename.concat dir name) (fun oc -> output_string oc data))
    files;
  Fun.protect
    ~finally:(fun () ->
      Array.iter (fun n -> Sys.remove (Filename.concat dir n)) (Sys.readdir dir);
      Sys.rmdir dir)
    (fun () -> f dir)

let load ?(known = known) kind files = with_folder files (fun dir -> D.load ~known kind ~dir)

let model = function
  | Ok (Midi_synth.Mt32 r) -> Some (Midi_mt32_rom.model r)
  | Ok (Midi_synth.Silent | Midi_synth.General_midi _) | Error _ -> None

let test_gm () =
  check "one bank, its name in capitals"
    (match load D.Gm [ ("Bank.SF2", sf2); ("README.TXT", "") ] with
     | Ok (Midi_synth.General_midi _) -> true
     | Ok (Midi_synth.Silent | Midi_synth.Mt32 _) | Error _ -> false);
  check "no bank" (match load D.Gm [ ("README.TXT", "") ] with Error (D.No_bank _) -> true | Ok _ | Error _ -> false);
  check "two banks, named in order"
    (load D.Gm [ ("b.sf2", sf2); ("a.sf2", sf2) ] = Error (D.Several [ "a.sf2"; "b.sf2" ]));
  check "a bank that does not parse"
    (match load D.Gm [ ("x.sf2", "not a bank") ] with Error (D.Bad_bank _) -> true | Ok _ | Error _ -> false);
  (* macOS writes ._bank.sf2 beside bank.sf2 on a FAT disk; a folder
     named like a bank is no bank either *)
  check "a hidden name and a folder are not banks"
    (with_folder
       [ ("bank.sf2", sf2); ("._bank.sf2", "AppleDouble") ]
       (fun dir ->
         let sub = Filename.concat dir "old.sf2" in
         Sys.mkdir sub 0o755;
         Fun.protect
           ~finally:(fun () -> Sys.rmdir sub)
           (fun () ->
             match D.load ~known D.Gm ~dir with
             | Ok (Midi_synth.General_midi _) -> true
             | Ok (Midi_synth.Silent | Midi_synth.Mt32 _) | Error _ -> false)))

let test_mt32 () =
  check "the MT-32 pair" (model (load D.Mt32 mt32_pair) = Some Midi_mt32_rom.Mt32);
  check "both pairs: the MT-32's" (model (load D.Mt32 (cm32l_pair @ mt32_pair)) = Some Midi_mt32_rom.Mt32);
  check "half an MT-32 pair: the CM-32L's"
    (model (load D.Mt32 (List.hd mt32_pair :: cm32l_pair)) = Some Midi_mt32_rom.Cm32l);
  check "names in small letters"
    (model (load D.Mt32 (List.map (fun (n, d) -> (String.lowercase_ascii n, d)) cm32l_pair))
    = Some Midi_mt32_rom.Cm32l);
  check "no pair" (match load D.Mt32 (List.tl mt32_pair) with Error (D.No_roms _) -> true | Ok _ | Error _ -> false);
  check "a whole pair that does not load: the next is not tried"
    (match load ~known:cm32l_known D.Mt32 (mt32_pair @ cm32l_pair) with
     | Error (D.Bad_roms (Midi_mt32_rom.Unknown _)) -> true
     | Ok _ | Error _ -> false);
  (* two names of one ROM in different cases: only a file system that
     tells them apart can hold both *)
  with_folder [ ("probe", "") ] (fun dir ->
      if not (Sys.file_exists (Filename.concat dir "PROBE")) then
        check "one ROM under two names"
          (with_folder (("mt32_pcm.rom", mt32_pcm) :: mt32_pair) (fun dir -> D.load ~known D.Mt32 ~dir)
          = Error (D.Several [ "MT32_PCM.ROM"; "mt32_pcm.rom" ])));
  check "no folder"
    (match D.load ~known D.Mt32 ~dir:(Filename.concat (Filename.get_temp_dir_name ()) "midi_data_test_none") with
     | Error (D.Unreadable _) -> true
     | Ok _ | Error _ -> false);
  with_folder mt32_pair (fun dir ->
      (* an editor's lock file: a hidden link to nothing *)
      Unix.symlink "nowhere" (Filename.concat dir ".#lost.rom");
      check "a hidden link to nothing: not looked at" (Result.is_ok (D.load ~known D.Mt32 ~dir));
      Unix.symlink "nowhere" (Filename.concat dir "lost.rom");
      check "a link to nothing: the folder unreadable"
        (match D.load ~known D.Mt32 ~dir with Error (D.Unreadable _) -> true | Ok _ | Error _ -> false))

let test_flags () =
  check "the values" (List.map fst D.kinds = [ "gm"; "mt32" ]);
  let of_flags ?(output = "out.wav") = D.of_flags ~known ~output_flag:"--audio-out" ~output in
  check "neither flag" (of_flags None ~dir:"" = Ok None);
  check "--midi-dir alone" (of_flags None ~dir:"x" = Error "--midi-dir needs --midi gm|mt32");
  check "--midi alone" (of_flags (Some D.Gm) ~dir:"" = Error "--midi needs --midi-dir DIR");
  with_folder [ ("bank.sf2", sf2) ] (fun dir ->
      check "both" (Result.is_ok (of_flags (Some D.Gm) ~dir)));
  (* the folder is not there: the data would be an error if it were read *)
  check "no sound output: refused before the data is read"
    (of_flags ~output:"" (Some D.Gm) ~dir:"no-such-folder"
     = Error "--midi needs --audio-out: the module is heard only there");
  with_folder [] (fun dir ->
      check "data that does not load: named"
        (match of_flags (Some D.Mt32) ~dir with
         | Error e -> String.starts_with ~prefix:"--midi: no whole ROM pair" e
         | Ok _ -> false))

let () =
  test_gm ();
  test_mt32 ();
  test_flags ();
  if !failed > 0 then begin
    Printf.eprintf "%d failed\n" !failed;
    exit 1
  end;
  print_endline "MIDI data folder: all passed"
