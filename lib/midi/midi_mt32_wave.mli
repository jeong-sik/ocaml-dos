(** One LA32 wave generator (RFC 0009 「MT-32: LA 합성」): the sound of
    one partial before its pan, at the device's {!sample_rate}. It plays
    a synthesised wave or a PCM sample of the PCM ROM.

    {b Synthesised wave.} A square wave whose edges are quarter sines.
    One period is, in order: a rising quarter sine, a high stretch, a
    falling quarter sine, then the same below zero. The cutoff sets how
    long the quarter sines are against the period. At or below the
    middle cutoff (level 128) the stretches are empty and the wave is a
    sine; each level above makes the quarter sines 1/16 octave shorter,
    so the wave sharpens towards a square. Below the middle each level
    lowers the wave by 1/8 octave instead. The pulse width (above 128 of
    0-255) shortens the high stretch, the low one taking what it gives
    up. A sawtooth is the square wave times a cosine of the same period,
    so it sounds an octave up.

    Resonance adds a sine at the cutoff's frequency that restarts at
    each half period and dies away within it, the faster the lower the
    resonance (1-31). Under the quarter sines of the square wave it is
    faded in and out; it is 7.75 octaves down below the middle cutoff
    and fades in over the 16 levels above it. Munt (LA32WaveGenerator.h:25-57,
    LA32WaveGenerator.cpp:89-300) describes this model; this module
    computes it in linear samples with {!Midi_tables}' sine, not in the
    chip's logarithms, so it does not match Munt sample for sample.

    {b PCM.} The ROM holds a sample as a sign (bit 15) and a logarithm of
    its size (bits 0-14, 1/2048 octave a unit). The wave is read at the
    pitch's speed and interpolated linearly between two samples; a looped
    wave starts again from its beginning, any other ends the generator,
    and the sample of the step that passes its end is already 0.

    {b Level.} At attenuation 0 the square wave or a PCM sample peaks at
    {!full} - 1, the largest 13-bit size, so that the ring modulator
    keeps its sign (Munt's table interpolates up to 8189); each
    {!Midi_mt32_tables.octave} of attenuation halves it. The resonance
    sine counts double, so with it a synthesised sample can pass 8191. *)

type t

val sample_rate : int
(** 32000 Hz. *)

val full : int
(** 8192. *)

val pitch_max : int
(** 59392: the highest pitch, in 1/4096 octave. *)

val square_pitch : int
(** 37133: the pitch that gives a square wave the frequency of middle C,
    261.6 Hz (Munt TVP.cpp:116). A sawtooth needs an octave less. *)

val cutoff_middle : int
(** 128: the cutoff level below which the wave is a sine. *)

val cutoff_max : int
(** 240: the highest cutoff level. *)

val create : unit -> t
(** Silent until started. *)

val start_synth : t -> sawtooth:bool -> pulse_width:int -> resonance:int -> unit
(** A synthesised wave from its start, at attenuation 0, pitch 0 and the
    lowest cutoff. [pulse_width] is 0-255, [resonance] 1-31; outside,
    [Invalid_argument]. *)

val start_pcm : t -> Midi_mt32_rom.t -> Midi_mt32_rom.wave -> interpolated:bool -> unit
(** A PCM wave of the ROM from its first sample, at attenuation 0 and
    pitch 0. Without [interpolated] each sample is held until the next.
    [Invalid_argument] for a wave that runs past this ROM's PCM words,
    as one of a larger ROM can. *)

val set_attenuation : t -> int -> unit
(** In 1/4096 octave, 0 or more; [Invalid_argument] below 0. From
    {!Midi_mt32_tables.silence} up every sample is 0. *)

val set_pitch : t -> int -> unit
(** In 1/4096 octave, clamped to 0-{!pitch_max}. A synthesised wave of
    pitch [p] has the frequency 32000 x 2^(p / 4096 - 16) Hz; a PCM wave
    reads 2^(p / 4096 - 5) samples a sample, its own rate at 20480. *)

val set_cutoff : t -> int -> unit
(** A level 0-{!cutoff_max} with {!Midi_mt32_ramp.fraction_bits}
    fraction bits, clamped to that range. A PCM wave ignores it. *)

val next : t -> int
(** The next sample, then moves on; 0 once stopped. *)

val active : t -> bool
val is_pcm : t -> bool

val stop : t -> unit

val ring : int -> int -> int
(** Ring modulation of two samples: their product over {!full}. The
    chip's multiplier keeps 14 bits of each, so a sample past 8191 wraps
    round to the other sign first (Munt LA32WaveGenerator.cpp:428-455
    found this in recordings). *)
