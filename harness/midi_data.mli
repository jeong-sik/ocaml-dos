(** The sound data a [--midi] flag asks for, found in the folder of
    [--midi-dir] (RFC 0009 「음원 데이터 찾기」). Shared by the
    command-line tools. File names match in any case. A name that starts
    with a dot and anything that is not a file are not looked at. *)

type kind =
  | Gm  (** General MIDI from the folder's one SoundFont 2 file, [*.sf2] *)
  | Mt32
      (** A Roland MT-32 from [MT32_CONTROL.ROM] and [MT32_PCM.ROM]; when
          that pair is not whole, a CM-32L from [CM32L_CONTROL.ROM] and
          [CM32L_PCM.ROM] (the names Munt and DOSBox use) *)

val kinds : (string * kind) list
(** The flag's values: ["gm"] and ["mt32"]. *)

type error =
  | Unreadable of string  (** the system's message, which names the path *)
  | No_bank of string  (** the folder has no [*.sf2] *)
  | No_roms of string  (** the folder has neither pair whole *)
  | Several of string list
      (** files for one place: two [*.sf2], or two names of one ROM
          that differ in case *)
  | Bad_bank of { file : string; reason : string }  (** {!Midi_sf2.parse} refused it *)
  | Bad_roms of Midi_mt32_rom.error  (** {!Midi_mt32_rom.load} refused the pair *)

val error_message : error -> string

val load : known:Midi_mt32_rom.known -> kind -> dir:string -> (Midi_synth.device, error) result
(** The device the folder holds. The MT-32's ROMs are told apart by
    [known] ({!Midi_mt32_known.roms} for the real ones). A pair that is
    whole but does not load is an error: the CM-32L pair is not tried
    after it. *)

val of_flags :
  known:Midi_mt32_rom.known ->
  output_flag:string ->
  output:string ->
  kind option ->
  dir:string ->
  (Midi_synth.device option, string) result
(** What [--midi] and [--midi-dir] ask for together: [Ok None] when
    neither is given ([dir] [""]). Either one alone, both without the
    sound output [output_flag] ([output] [""]), or data that does not
    load, is an [Error] that names the flags. Without the output the
    data is not read: it would not be heard. *)
