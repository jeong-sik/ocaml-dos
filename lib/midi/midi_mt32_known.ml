(* The real MT-32 and CM-32L ROMs. See midi_mt32_known.mli.

   Copied, by a script, from Munt (mt32emu/src, f5b968c): the SHA-1 of
   each whole ROM from ROMInfo.cpp:59-85 and each control ROM's map from
   the ControlROMMaps table, Synth.cpp:111-122. The map's columns there:
   pcmTable, pcmCount, timbreA map/offset/compressed, timbreB
   map/offset/compressed, timbreR map/count, rhythmSettings/count,
   reserveSettings, panSettings, programSettings, rhythmMaxTable,
   patchMaxTable, systemMaxTable, timbreMaxTable. No real ROM was read
   in this repository. Midi_mt32_rom.load stops on a number that points
   outside the ROM it is given; a wrong number inside it would pass. *)

open Midi_mt32_rom

let roms =
  {
    controls =
      [
    ( "5a5cb5a77d7d55ee69657c2f870416daed52dea7",
      {
        name = "MT-32 1.04";
        model = Mt32;
        map =
          {
            pcm_table = 0x3000;
            pcm_count = 128;
            bank_a = { at = 0x8000; offset = 0x0000; compressed = false };
            bank_b = { at = 0xC000; offset = 0x4000; compressed = false };
            rhythm_bank = 0x3200;
            rhythm_timbres = Thirty;
            rhythm_keys = 0x73A6;
            reserve = 0x57C7;
            pan = 0x57E2;
            programs = 0x57D0;
            rhythm_max = 0x5252;
            patch_max = 0x525E;
            system_max = 0x526E;
            timbre_max = 0x520A;
          };
      } );
    ( "e17a3a6d265bf1fa150312061134293d2b58288c",
      {
        name = "MT-32 1.05";
        model = Mt32;
        map =
          {
            pcm_table = 0x3000;
            pcm_count = 128;
            bank_a = { at = 0x8000; offset = 0x0000; compressed = false };
            bank_b = { at = 0xC000; offset = 0x4000; compressed = false };
            rhythm_bank = 0x3200;
            rhythm_timbres = Thirty;
            rhythm_keys = 0x7414;
            reserve = 0x57C7;
            pan = 0x57E2;
            programs = 0x57D0;
            rhythm_max = 0x5252;
            patch_max = 0x525E;
            system_max = 0x526E;
            timbre_max = 0x520A;
          };
      } );
    ( "a553481f4e2794c10cfe597fef154eef0d8257de",
      {
        name = "MT-32 1.06";
        model = Mt32;
        map =
          {
            pcm_table = 0x3000;
            pcm_count = 128;
            bank_a = { at = 0x8000; offset = 0x0000; compressed = false };
            bank_b = { at = 0xC000; offset = 0x4000; compressed = false };
            rhythm_bank = 0x3200;
            rhythm_timbres = Thirty;
            rhythm_keys = 0x7414;
            reserve = 0x57D9;
            pan = 0x57F4;
            programs = 0x57E2;
            rhythm_max = 0x5264;
            patch_max = 0x5270;
            system_max = 0x5280;
            timbre_max = 0x521C;
          };
      } );
    ( "b083518fffb7f66b03c23b7eb4f868e62dc5a987",
      {
        name = "MT-32 1.07";
        model = Mt32;
        map =
          {
            pcm_table = 0x3000;
            pcm_count = 128;
            bank_a = { at = 0x8000; offset = 0x0000; compressed = false };
            bank_b = { at = 0xC000; offset = 0x4000; compressed = false };
            rhythm_bank = 0x3200;
            rhythm_timbres = Thirty;
            rhythm_keys = 0x73FE;
            reserve = 0x57B1;
            pan = 0x57CC;
            programs = 0x57BA;
            rhythm_max = 0x523C;
            patch_max = 0x5248;
            system_max = 0x5258;
            timbre_max = 0x51F4;
          };
      } );
    ( "7b8c2a5ddb42fd0732e2f22b3340dcf5360edf92",
      {
        name = "MT-32 Blue Ridge";
        model = Mt32;
        map =
          {
            pcm_table = 0x3000;
            pcm_count = 128;
            bank_a = { at = 0x8000; offset = 0x0000; compressed = false };
            bank_b = { at = 0xC000; offset = 0x4000; compressed = false };
            rhythm_bank = 0x3200;
            rhythm_timbres = Thirty;
            rhythm_keys = 0x741C;
            reserve = 0x57E5;
            pan = 0x5800;
            programs = 0x57EE;
            rhythm_max = 0x5270;
            patch_max = 0x527C;
            system_max = 0x528C;
            timbre_max = 0x5228;
          };
      } );
    ( "5837064c9df4741a55f7c4d8787ac158dff2d3ce",
      {
        name = "MT-32 2.03";
        model = Mt32;
        map =
          {
            pcm_table = 0x8100;
            pcm_count = 128;
            bank_a = { at = 0x8000; offset = 0x8000; compressed = true };
            bank_b = { at = 0x8080; offset = 0x8000; compressed = true };
            rhythm_bank = 0x8500;
            rhythm_timbres = Sixty_four;
            rhythm_keys = 0x8580;
            reserve = 0x4F49;
            pan = 0x4F64;
            programs = 0x4F52;
            rhythm_max = 0x4885;
            patch_max = 0x4889;
            system_max = 0x48A2;
            timbre_max = 0x48B9;
          };
      } );
    ( "2c16432b6c73dd2a3947cba950a0f4c19d6180eb",
      {
        name = "MT-32 2.04";
        model = Mt32;
        map =
          {
            pcm_table = 0x8100;
            pcm_count = 128;
            bank_a = { at = 0x8000; offset = 0x8000; compressed = true };
            bank_b = { at = 0x8080; offset = 0x8000; compressed = true };
            rhythm_bank = 0x8500;
            rhythm_timbres = Sixty_four;
            rhythm_keys = 0x8580;
            reserve = 0x4F5D;
            pan = 0x4F78;
            programs = 0x4F66;
            rhythm_max = 0x4899;
            patch_max = 0x489D;
            system_max = 0x48B6;
            timbre_max = 0x48CD;
          };
      } );
    ( "2869cf4c235d671668cfcb62415e2ce8323ad4ed",
      {
        name = "MT-32 2.06";
        model = Mt32;
        map =
          {
            pcm_table = 0x8100;
            pcm_count = 128;
            bank_a = { at = 0x8000; offset = 0x8000; compressed = true };
            bank_b = { at = 0x8080; offset = 0x8000; compressed = true };
            rhythm_bank = 0x8500;
            rhythm_timbres = Sixty_four;
            rhythm_keys = 0x8580;
            reserve = 0x4F69;
            pan = 0x4F84;
            programs = 0x4F72;
            rhythm_max = 0x48A5;
            patch_max = 0x48A9;
            system_max = 0x48C2;
            timbre_max = 0x48D9;
          };
      } );
    ( "47b52adefedaec475c925e54340e37673c11707c",
      {
        name = "MT-32 2.07";
        model = Mt32;
        map =
          {
            pcm_table = 0x8100;
            pcm_count = 128;
            bank_a = { at = 0x8000; offset = 0x8000; compressed = true };
            bank_b = { at = 0x8080; offset = 0x8000; compressed = true };
            rhythm_bank = 0x8500;
            rhythm_timbres = Sixty_four;
            rhythm_keys = 0x8580;
            reserve = 0x4F81;
            pan = 0x4F9C;
            programs = 0x4F8A;
            rhythm_max = 0x48B9;
            patch_max = 0x48BD;
            system_max = 0x48D6;
            timbre_max = 0x48ED;
          };
      } );
    ( "73683d585cd6948cc19547942ca0e14a0319456d",
      {
        name = "CM-32L 1.00";
        model = Cm32l;
        map =
          {
            pcm_table = 0x8100;
            pcm_count = 256;
            bank_a = { at = 0x8000; offset = 0x8000; compressed = true };
            bank_b = { at = 0x8080; offset = 0x8000; compressed = true };
            rhythm_bank = 0x8500;
            rhythm_timbres = Sixty_four;
            rhythm_keys = 0x8580;
            reserve = 0x4F65;
            pan = 0x4F80;
            programs = 0x4F6E;
            rhythm_max = 0x48A1;
            patch_max = 0x48A5;
            system_max = 0x48BE;
            timbre_max = 0x48D5;
          };
      } );
    ( "a439fbb390da38cada95a7cbb1d6ca199cd66ef8",
      {
        name = "CM-32L 1.02";
        model = Cm32l;
        map =
          {
            pcm_table = 0x8100;
            pcm_count = 256;
            bank_a = { at = 0x8000; offset = 0x8000; compressed = true };
            bank_b = { at = 0x8080; offset = 0x8000; compressed = true };
            rhythm_bank = 0x8500;
            rhythm_timbres = Sixty_four;
            rhythm_keys = 0x8580;
            reserve = 0x4F93;
            pan = 0x4FAE;
            programs = 0x4F9C;
            rhythm_max = 0x48CB;
            patch_max = 0x48CF;
            system_max = 0x48E8;
            timbre_max = 0x48FF;
          };
      } );
    ( "dc1c5b1b90a4646d00f7daf3679733c7badc7077",
      {
        name = "CM-32LN 1.00";
        model = Cm32l;
        map =
          {
            pcm_table = 0x8100;
            pcm_count = 256;
            bank_a = { at = 0x8000; offset = 0x8000; compressed = true };
            bank_b = { at = 0x8080; offset = 0x8000; compressed = true };
            rhythm_bank = 0x8500;
            rhythm_timbres = Sixty_four;
            rhythm_keys = 0x8580;
            reserve = 0x4EC7;
            pan = 0x4EE2;
            programs = 0x4ED0;
            rhythm_max = 0x47FF;
            patch_max = 0x4803;
            system_max = 0x481C;
            timbre_max = 0x4833;
          };
      } );
      ];
    pcms = [ ("f6b1eebc4b2d200ec6d3d21d51325d5b48c60252", Mt32); ("289cc298ad532b702461bfc738009d9ebe8025ea", Cm32l) ];
  }
