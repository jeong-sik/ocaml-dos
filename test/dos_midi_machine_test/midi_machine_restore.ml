(* RFC 0009 「스냅숏」 in the machine: the MIDI bytes of 330h and of the
   DSP leave settings with sound on or off, a restored card's included,
   so the snapshot is the same either way, its tag 4 record included,
   even before an MT-32 has played what it queued. A machine restored
   from it, or one whose sound comes on late, plays the next note on the
   MT-32 timbre and program the bytes before set, as a machine that had
   sound on all along does; one at power-on plays other samples. *)

open Midi_machine_fixture

(* Roland DT1 to [address] on the MT-32, 7-bit address arithmetic *)
let dt1 base n data =
  let linear = ((base lsr 16) * 128 * 128) + (((base lsr 8) land 0x7F) * 128) + (base land 0x7F) + n in
  let a = [ linear / (128 * 128); (linear / 128) mod 128; linear mod 128 ] in
  let sum = List.fold_left ( + ) 0 (a @ data) in
  (0xF0 :: [ 0x41; 0x10; 0x16; 0x12 ]) @ a @ data @ [ (128 - (sum mod 128)) mod 128; 0xF7 ]

let patches = 0x050000
let timbres = 0x080000
let timbre_size = 246
let padded = 256

(* the test ROM's timbre 4 sounds through the samples taken; part 1's
   own at power-on is timbre 0 *)
let rom_timbre = 4
let slot = 3
let program = 5

(* ROM timbre 4 into bank M, a patch naming it (group 2), part 1's
   program change to it *)
let timbre_bytes =
  dt1 timbres (slot * padded)
    (List.init timbre_size (fun k -> Char.code (Midi_mt32_rom.timbres wide).[(rom_timbre * padded) + k]))
  @ dt1 patches (program * 8) [ 2; slot ]
  @ [ 0xC1; program ]

let settings_at = 1000
let note_at = late + 50_001
let stop = late + 400_000
let before_of path = setup path @ sends path ~cycle:settings_at timbre_bytes
let before = before_of Mpu
let note = sends Mpu ~cycle:note_at mt32_note_on

let restore_exn s =
  match Dos_snapshot.restore s with
  | Ok m -> m
  | Error e -> failwith (Dos_snapshot.error_to_string e)

let settings_bytes m =
  match Dos_ports.midi_settings (ports m) with
  | None -> None
  | Some s ->
    let w = Dos_snap_codec.writer () in
    Midi_settings.save (Dos_snap_codec.midi_sink w) s;
    Some (Dos_snap_codec.contents w)

let test_snapshot () =
  let snapshot ~audio =
    let m = machine ~midi:mt32 Mpu in
    if audio then Dos_ports.start_audio ~midi:mt32 (ports m) ~rate ~cycle:0;
    (* saved while the note sounds *)
    run m (before @ note);
    advance m (note_at + 1000);
    (m, save_exn m)
  in
  let on, saved = snapshot ~audio:true and off, saved_off = snapshot ~audio:false in
  check "MIDI settings: sound on or off, the same settings" (settings_bytes on = settings_bytes off);
  check "MIDI settings: sound on or off, the same snapshot" (saved = saved_off);
  (* saved at the last byte: the MT-32 still holds the program change in
     its queue, the settings have taken it *)
  let at_once ~audio =
    let m = machine ~midi:mt32 Mpu in
    if audio then Dos_ports.start_audio ~midi:mt32 (ports m) ~rate ~cycle:0;
    run m before;
    save_exn m
  in
  check "saved before the module played the bytes: the same snapshot" (at_once ~audio:true = at_once ~audio:false);
  let back = restore_exn saved in
  check "restored: the MT-32's settings"
    (match Dos_machine.midi_kind back with
     | Some k -> Midi_settings.equal_kind k (Midi_settings.Mt32 (Midi_mt32_rom.profile wide))
     | None -> false);
  check "restored: the settings the bytes left" (settings_bytes back = settings_bytes off);
  check "restored: saves the same snapshot" (save_exn back = saved);
  check "no MIDI settings: no record" (settings_bytes (machine ~midi:S.Silent Mpu) = None);
  (* the DSP's bytes reach the settings with sound off, and again once a
     snapshot has made its card afresh *)
  let by_dsp = before_of Byte_38 in
  let heard = machine ~midi:mt32 Byte_38 in
  run heard by_dsp;
  check "38h: the bytes leave settings with sound off"
    (settings_bytes heard <> settings_bytes (machine ~midi:mt32 Byte_38));
  let back = restore_exn (save_exn (machine ~midi:mt32 Byte_38)) in
  run back by_dsp;
  check "38h after a restore: the same settings" (settings_bytes back = settings_bytes heard)

(* The samples from [late] of a machine that heard [before] with sound
   off, then turned sound on at [late] *)
let sound_from_late m =
  Dos_ports.start_audio ~midi:mt32 (ports m) ~rate ~cycle:late;
  run m note;
  take m ~cycle:stop

let test_restore () =
  let all_along = machine ~midi:mt32 Mpu in
  Dos_ports.start_audio ~midi:mt32 (ports all_along) ~rate ~cycle:0;
  run all_along (before @ note);
  let from_start = take all_along ~cycle:stop in
  let want = Array.sub from_start frames (Array.length from_start - frames) in
  let saved = machine ~midi:mt32 Mpu in
  run saved before;
  advance saved late;
  let restored = sound_from_late (restore_exn (save_exn saved)) in
  check "restored: the note sounds" (Array.exists (( <> ) 0) restored);
  check "restored: the samples of a machine with sound on all along" (restored = want);
  let kept = machine ~midi:mt32 Mpu in
  run kept before;
  advance kept late;
  check "sound on late: the same samples" (sound_from_late kept = want);
  let fresh = machine ~midi:mt32 Mpu in
  run fresh (setup Mpu);
  advance fresh late;
  check "at power-on instead: other samples" (sound_from_late fresh <> want)

let test () =
  test_snapshot ();
  test_restore ()
