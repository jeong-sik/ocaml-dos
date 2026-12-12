(* RFC 0009 stages 4 and 5: the MT-32, with ROM-shaped bytes the tests
   build (Mt32_rom_builder, Mt32_timbre_builder). The tests live in
   Mt32_rom_test (SHA-1, telling ROMs apart, decoding), Mt32_memory_test
   (the power-on state, writes, All Reset), Mt32_wave_test (the LA32
   model: tables, ramps, one wave generator), Mt32_timbre_test (timbre
   bytes, bias and key time), Mt32_tva_test, Mt32_tvf_test and
   Mt32_tvp_test (one partial's envelopes), Mt32_partial_test,
   Mt32_voices_test, Mt32_cutting_test, Mt32_parts_test and
   Mt32_rhythm_test (partials, notes and parts), Mt32_device_test (the
   device and Midi_synth's Mt32). *)

let () =
  Mt32_rom_test.run ();
  Mt32_memory_test.run ();
  Mt32_wave_test.run ();
  Mt32_timbre_test.run ();
  Mt32_tva_test.run ();
  Mt32_tvf_test.run ();
  Mt32_tvp_test.run ();
  Mt32_partial_test.run ();
  Mt32_voices_test.run ();
  Mt32_cutting_test.run ();
  Mt32_parts_test.run ();
  Mt32_rhythm_test.run ();
  Mt32_device_test.run ();
  if !Mt32_fixture.failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !Mt32_fixture.failed;
    exit 1
  end;
  print_endline "MIDI MT-32 (ROM, memory, SysEx, LA32, envelopes, parts, device): all passed"
