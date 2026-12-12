(** SHA-1 (FIPS 180-4) of a byte string, to tell MT-32 ROM images apart
    (RFC 0009 「음원 데이터 찾기」). The standard library has no SHA-1;
    nothing here is for security. *)

val digest : string -> string
(** The 160-bit digest as 40 lowercase hexadecimal digits. *)
