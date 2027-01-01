(** Reads board files saved by the original version of Hyperzeux.

    That format spent about 25 bytes on each cell of each layer. It is supported only so that old boards can be opened;
    saving them again converts them to the format described in [BoardFile]. *)

val decode : string -> (Blueprint.t, string) result
(** [decode data] is the blueprint stored in [data], the contents of an old board file,
    or [Error reason] if [data] can't be understood *)
