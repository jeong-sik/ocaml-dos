(* RFC 0009 stage 4: the MT-32's ROMs, memory and SysEx, with ROM-shaped
   bytes the tests build (Mt32_rom_builder). The tests live in
   Mt32_rom_test (SHA-1, telling ROMs apart, decoding) and
   Mt32_memory_test (the power-on state, writes, All Reset). *)

let () =
  Mt32_rom_test.run ();
  Mt32_memory_test.run ();
  if !Mt32_fixture.failed > 0 then begin
    Printf.eprintf "%d failure(s)\n%!" !Mt32_fixture.failed;
    exit 1
  end;
  print_endline "MIDI MT-32 (ROM, memory, SysEx): all passed"
