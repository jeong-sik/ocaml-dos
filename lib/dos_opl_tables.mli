(** The YM3812's fixed numbers (RFC 0006 stage 5), each from a formula or
    a table of the YM3812 Application Manual (Yamaha, 1994 scan on the
    Internet Archive, "Yamaha YM 3812 Application Manual").

    Levels are attenuations. The envelope counts in steps of 0.1875 dB
    (manual 3-3: 96 dB at that resolution, 512 steps). The waveform counts
    in eighths of a step, 1/256 of a factor of two: 256 of them halve the
    output. *)

val log_sin : int -> int
(** [log_sin i], [i] in 0..255: the attenuation of [sin ((i + 0.5) * pi /
    512)], a quarter of a sine in 256 points, as [round (-log2 (sin x) *
    256)]. 2137 at 0, 0 at 255. *)

val exp_out : int -> negative:bool -> int
(** [exp_out l ~negative]: a full-scale output attenuated by [l] (any [l
    >= 0]): [2 * (1024 + round ((2 ** ((255 - l mod 256) / 256) - 1) *
    1024))], negated when [negative], then shifted right by [l / 256]
    rounding down. 4084 at 0, -4084 negated; a shift of 13 or more
    (from 3328) leaves 0 of either sign. *)

val multiple_x2 : int -> int
(** Twice the frequency multiple of MULTI ([20h] bits 0-3, manual Table
    3-1): 1 for MULTI 0 (a half), then 2, 4, .. 20, with 11 like 10, 13
    like 12 and 14, 15 at 15. *)

val key_scale_level : block:int -> fnum:int -> int
(** The attenuation in envelope steps that key scaling at 3 dB an octave
    gives this block and F-number (manual Table 3-5). The table's row for
    block 7 is indexed by the top four bits of the F-number; each block
    below is 3 dB (16 steps) less, down to 0. 1.5 dB an octave is half of
    it, 6 dB twice. *)

val rate_steps : rate:int -> counter:int -> int
(** How many envelope steps an envelope at [rate] (0..63, after key
    scaling) moves on the sample when the chip's sample counter is
    [counter]. Rate 4 (R=1) moves one step every 4096 samples on average and
    every 4 more doubles the speed, up to 4 steps a sample from rate 60 on;
    the low two bits of the rate add 1/4, 2/4, 3/4 between. The manual's
    Table 3-6 is these speeds: decay from 0 to 96 dB takes 39280.64 ms at
    rate 4 and 2.40 ms at 60 (at 50000 samples a second, 3.6 MHz: 480 steps
    at 1/4096 and at 4 a sample). Rate 0 never moves. *)
