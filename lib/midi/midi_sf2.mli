(** A SoundFont 2 bank read from its file bytes (SoundFont Technical
    Specification 2.04, chapters 3-8). Nothing here makes sound; the
    General MIDI device ({!Midi_gm}) plays what this finds.

    {b What is read.} The RIFF form [sfbk]: the [ifil] version in [INFO]
    (major version 2), the 16-bit samples of [smpl] in [sdta] (an [sm24]
    chunk of extra low bits is ignored), and the nine [pdta] tables.
    Records must have their sizes and terminal records, and every index
    must stay inside the table it points into (7.2-7.10); otherwise the
    bank is refused.

    {b Zones.} A preset's or an instrument's first zone is global when its
    last generator is not [instrument] (41) or [sampleID] (53); any other
    zone without one is dropped (7.3, 7.7). Generators after that last one
    are dropped. A zone whose sample lies in ROM (type bit 15) is dropped:
    there is no ROM here.

    {b Modulators} are kept as read; {!Midi_sf2_mod} decides which it can
    use. *)

type modulator = {
  source : int;      (** sfModSrcOper *)
  dest : int;        (** sfModDestOper *)
  amount : int;      (** signed *)
  amount_source : int;
  transform : int;
}

type zone = {
  gens : (int * int) list;
      (** Generator number and its amount as a signed 16-bit value, in file
          order. A range (43, 44) is [lo lor (hi lsl 8)] with [lo], [hi]
          0-127. *)
  mods : modulator list;
  target : int;
      (** The instrument (in a preset zone) or sample (in an instrument
          zone) the zone plays. *)
}

type instrument = { global : zone option; zones : zone array }

type preset = {
  name : string;
  program : int;
  bank : int;
  p_global : zone option;
  p_zones : zone array;
}

type sample = {
  s_name : string;
  start : int;          (** first point, in [smpl] *)
  end_ : int;           (** first point after the sample *)
  loop_start : int;     (** first point of the loop *)
  loop_end : int;       (** first point after the loop *)
  rate : int;           (** Hz; one past 1 to 2^19 is moved to the nearest end (7.10) *)
  root : int;           (** original pitch; 60 for an unpitched or illegal one *)
  correction : int;     (** cents *)
}

type t

val parse : string -> (t, string) result
(** The bank in a file's bytes. *)

val presets : t -> preset array
val instruments : t -> instrument array
val samples : t -> sample array

val find_preset : t -> bank:int -> program:int -> preset option
(** The first preset of that bank and program in the file (7.2). *)

val point : t -> int -> int
(** A point of [smpl], signed 16-bit; 0 outside it. *)

val points : t -> int
(** How many points [smpl] holds. *)

(** {1 Generator numbers} (8.1.2) *)

val gen_start_offset : int
val gen_end_offset : int
val gen_loop_start_offset : int
val gen_loop_end_offset : int
val gen_start_coarse : int
val gen_mod_lfo_to_pitch : int
val gen_vib_lfo_to_pitch : int
val gen_mod_env_to_pitch : int
val gen_filter_fc : int
val gen_filter_q : int
val gen_mod_lfo_to_fc : int
val gen_mod_env_to_fc : int
val gen_end_coarse : int
val gen_mod_lfo_to_volume : int
val gen_pan : int
val gen_mod_lfo_delay : int
val gen_mod_lfo_freq : int
val gen_vib_lfo_delay : int
val gen_vib_lfo_freq : int
val gen_mod_env_delay : int
(** The modulation envelope's six generators follow in order: delay,
    attack, hold, decay, sustain, release (25-30), then key number to hold
    and decay (31, 32). *)

val gen_vol_env_delay : int
(** The same for the volume envelope (33-40). *)

val gen_instrument : int
val gen_key_range : int
val gen_vel_range : int
val gen_loop_start_coarse : int
val gen_keynum : int
val gen_velocity : int
val gen_attenuation : int
val gen_loop_end_coarse : int
val gen_coarse_tune : int
val gen_fine_tune : int
val gen_sample_id : int
val gen_sample_modes : int
val gen_scale_tuning : int
val gen_exclusive_class : int
val gen_root_key : int
val gen_count : int
(** 61: generators 0-60 *)

val default : int -> int
(** A generator's default (8.1.3). *)

val preset_level : int -> bool
(** Whether a preset zone may set the generator (8.5): not the sample
    offsets, key number, velocity, sample modes, exclusive class and root
    key, nor the sample itself. *)
