(* RFC 0009 stage 4: the MT-32's ROMs, with ROM-shaped bytes the tests
   build (Mt32_rom_builder). Mt32_rom_test holds SHA-1, telling ROMs
   apart and decoding. *)

let () =
  Mt32_rom_test.run ();
  if !Mt32_fixture.failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !Mt32_fixture.failed;
    exit 1
  end;
  print_endline "MIDI MT-32 (ROM): all passed"
