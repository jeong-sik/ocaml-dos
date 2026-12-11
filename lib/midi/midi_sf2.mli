(** A SoundFont 2 bank read from its file bytes (SoundFont Technical
    Specification 2.04, chapters 3-8). Nothing here makes sound; the
    General MIDI device ({!Midi_gm}) plays what this finds.

    {b What is read.} The RIFF form [sfbk]: the [ifil] version in [INFO]
    (major version 2), the 16-bit samples of [smpl] in [sdta] (an [sm24]
    chunk of extra low bits is ignored), and the nine [pdta] tables.
    The bank is refused when chapter 7 calls it structurally unsound: a
    table missing or not a whole number of records, fewer records than a
    header table needs, a terminal record whose index is not the last
    entry of the table it points into, indices that go backwards, or a
    zone that names an instrument or sample past the last one.

    {b Zones.} A zone's generators end at its link generator, [instrument]
    (41) in a preset and [sampleID] (53) in an instrument; generators after
    it are ignored. A preset's or an instrument's first zone without a
    link generator is its global zone; any other zone without one is
    ignored (7.3, 7.7). A key range counts only as a zone's first
    generator, a velocity range only as its first or right after the key
    range (7.5, 7.9); elsewhere they are ignored. A local zone without a
    range of its own takes the global zone's.

    {b Samples} that cannot be played are kept in {!samples} but every
    zone that plays one is dropped: a sample in ROM (type bit 15; there is
    no ROM here), one that lies outside [smpl], one of rate 0. 7.10 would
    refuse the file for a ROM sample without an [irom] chunk and play a
    rate of 0 at some practical rate; RFC 0009 drops the zones instead,
    so a bank with one bad sample still plays the rest.

    {b Modulators} of a zone are kept once per source, destination and
    amount source, the later of two such in the place of the first (7.4,
    7.8), and at most {!mods_per_zone} of them, the first in the file
    whether {!Midi_sf2_mod} can use them or not. *)

type modulator = {
  source : int;      (** sfModSrcOper *)
  dest : int;        (** sfModDestOper *)
  amount : int;      (** signed *)
  amount_source : int;
  transform : int;
}

type range = { lo : int; hi : int }
(** Keys or velocities [lo] to [hi], both included; none when [lo > hi]. *)

type zone = {
  gens : (int * int) list;
      (** Generator number (0-60) and its amount as a signed 16-bit value,
          without the ranges and the link generator; each number once,
          the last of a kind in the zone (7.5, 7.9), in number order. *)
  mods : modulator list;  (** at most {!mods_per_zone} *)
  target : int;
      (** The instrument (in a preset zone) or sample (in an instrument
          zone) the zone plays; -1 in a global zone. *)
  keys : range;
  vels : range;
      (** The ranges the zone plays: its own, else its global zone's, else
          0-127. *)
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
  rate : int;           (** Hz; one above 2^19 is moved down to it (7.10) *)
  root : int;           (** original pitch; 60 for an unpitched or illegal one *)
  correction : int;     (** cents *)
}

type t

val parse : string -> (t, string) result
(** The bank in a file's bytes. *)

val presets : t -> preset array
val instruments : t -> instrument array
val samples : t -> sample array

val mods_per_zone : int
(** 64: what a voice does for each controller message stays bounded
    whatever the bank. *)

val find_preset : t -> bank:int -> program:int -> preset option
(** The first preset of that bank and program in the file that has a
    zone; one without zones is ignored (7.2). *)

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
