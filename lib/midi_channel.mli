(** One General MIDI channel's settings: program and bank, the 128
    controllers, pressure, pitch bend, and the registered parameters (RPN)
    set through data entry. Voices read these; this module makes no sound.

    {b Power-on} (and {!create}): program 0, bank 0, volume (CC7) 100, pan
    (CC10) 64, expression (CC11) 127, the RPN select (CC101, CC100) 127
    so that no parameter is selected, every other controller 0, pitch
    bend at the centre, bend range 2 semitones (GM Level 1), no tuning.

    {b Bank select.} CC0 sets the bank; it takes effect at the next program
    change, as the MIDI specification asks. CC32 is kept but not used: a
    SoundFont 2 bank number is one value of 0-127.

    {b Data entry} (CC6 coarse, CC38 fine) goes to the parameter selected
    by CC101/CC100 (RPN) or CC99/CC98 (NRPN). RPN 0 is the bend range (CC6
    semitones, CC38 cents), RPN 1 the fine tuning (14 bits, 8192 = 0, one
    step 100/8192 cent), RPN 2 the coarse tuning (CC6 - 64 semitones;
    CC38 is dropped). Each data byte sets its own half: CC6 alone keeps
    the cents of RPN 0 and the low seven bits of RPN 1 from before. RPN
    7F7Fh selects nothing. CC99 or CC98 selects NRPN, whose data entry is
    dropped: General MIDI has no NRPN.

    {b Reset all controllers} (CC121, MMA RP-015): modulation, sustain and
    the other pedals (CC64-67), channel and key pressure to 0, expression
    to 127, pitch bend to the centre, the RPN select to 127 (nothing
    selected). Program, bank,
    volume, pan, bend range and tuning stay. *)

type t

val create : unit -> t

val copy : t -> t

val program : t -> int
val bank : t -> int
(** The bank the current program was chosen from. *)

val set_program : t -> int -> unit
(** A program change: [program] 0-127; the bank selected by CC0 since takes
    effect. *)

val control : t -> int -> int -> unit
(** [control t controller value], both 0-127. CC121 resets as
    {!reset_all_controllers} does. *)

val controller : t -> int -> int
(** The last value of a controller, 0-127. *)

val set_pressure : t -> int -> unit
val pressure : t -> int
val set_key_pressure : t -> key:int -> int -> unit
val key_pressure : t -> key:int -> int

val set_bend : t -> int -> unit
(** 0-16383; 8192 is the centre. *)

val bend : t -> int

val sustained : t -> bool
(** CC64 is 64 or more. *)

val bend_range_cents : t -> int
(** RPN 0 in cents. *)

val bend_cents_q8 : t -> int
(** The pitch bend as an offset in 1/256 cent: full bend up is the bend
    range less one step in 8192, full down the bend range. *)

val tuning_cents_q8 : t -> int
(** RPN 2 plus RPN 1, in 1/256 cent. *)

val reset_all_controllers : t -> unit
(** CC121. *)

val power_on : t -> unit
(** Back to the power-on settings (a GM System On message). *)

val save : Midi_state_io.sink -> t -> unit
(** Every setting above. *)

val load : Midi_state_io.source -> t
(** What {!save} wrote; a value outside its range is refused. *)
