(* RFC 0009 stage 3: the General MIDI device playing a SoundFont 2 bank.
   The tests live in Gm_bank_test (reading the bank), Gm_sound_test (what
   a voice sounds like), Gm_filter_test (its filter) and Gm_voice_test
   (notes, voices, modulators, the ends of every range, the fixed output
   of a byte script). *)

let () =
  Gm_bank_test.run ();
  Gm_sound_test.run ();
  Gm_filter_test.run ();
  Gm_voice_test.run ();
  if !Gm_fixture.failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !Gm_fixture.failed;
    exit 1
  end;
  print_endline "MIDI GM (SoundFont 2): all passed"
