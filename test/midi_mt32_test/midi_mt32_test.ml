(* RFC 0009 stages 4 and 5: the MT-32, with ROM-shaped bytes the tests
   build (Mt32_rom_builder, Mt32_timbre_builder). The tests live in
   Mt32_rom_test (SHA-1, telling ROMs apart, decoding), Mt32_memory_test
   (the power-on state, writes, All Reset), Mt32_wave_test (the LA32
   model: tables, ramps, one wave generator), Mt32_envelope_test (TVA,
   TVF) and Mt32_pitch_test (timbres, TVP). *)

let () =
  Mt32_rom_test.run ();
  Mt32_memory_test.run ();
  Mt32_wave_test.run ();
  Mt32_envelope_test.run ();
  Mt32_pitch_test.run ();
  if !Mt32_fixture.failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !Mt32_fixture.failed;
    exit 1
  end;
  print_endline "MIDI MT-32 (ROM, memory, SysEx, LA32, envelopes): all passed"
