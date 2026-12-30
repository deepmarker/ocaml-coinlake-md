open Core

(** Reading what {!Writer} wrote: a run of messages, each preceded by its length. *)

type event =
  | Message of Md_schema.t
  | Skipped of { template_id : int }
  (** Of our schema, but newer than this reader: passed over. *)

(** Calls [f] on each message of [buf]'s window, in order. Stops at the first that cannot
    be read, the ones before it having been handled. *)
val iter : ([> read ], Iobuf.seek) Iobuf.t -> f:(event -> unit) -> unit Or_error.t
