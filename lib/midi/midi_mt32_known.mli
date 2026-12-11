(** The real ROMs: the twelve full control ROMs Munt knows (MT-32 1.04,
    1.05, 1.06, 1.07, Blue Ridge, 2.03, 2.04, 2.06, 2.07; CM-32L 1.00,
    1.02; CM-32LN 1.00) and the two PCM ROMs. ROMs dumped in two halves
    are not in it (RFC 0009 「음원 데이터 찾기」). *)

val roms : Midi_mt32_rom.known
