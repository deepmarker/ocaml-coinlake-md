open Core

(** The instruments a stream has named: what its [Instrument] messages say, looked up by
    the identity the other messages carry.

    Keyed by publisher and instrument, since ids are allocated per venue, and it keeps the
    intervals, so that a message resolves at its own time: either side of a rename, to the
    symbol it was published under. *)

type t

val create : unit -> t
val add : t -> Md_schema.Instrument.t -> unit

(** [None] when the stream has not named the instrument for that time: the producer sent
    data before saying what it was of, or the reader came after it had. *)
val find : t -> publisher_id:int -> instrument_id:int -> ts:Time_ns.t -> string option

(** How many instruments are known, and from how many messages. *)
val length : t -> int

val announcements : t -> int

(** By publisher and instrument, each with its intervals, oldest first. *)
val to_alist : t -> ((int * int) * Md_schema.Instrument.t list) list
