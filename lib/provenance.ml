open Core

(** Where a book message comes from and how it joins the one before: what a connection
    knows about it, as opposed to what the message says. *)
type t =
  { session_id : int64
    (** Differs whenever the connection does; nothing else is meant by it. 0 is no
        session: a REST image is whole on its own. *)
  ; first_update_id : int64 option
  ; last_update_id : int64 option
  ; coverage : int option (** levels the message could carry; none when not known *)
  ; origin : Md_schema.Origin.t option
  ; rule : Md_schema.Rule.t option
  ; snapshot : bool
  ; includes_rpi : bool
  ; capped : bool (** [coverage] is a limit, not the whole book *)
  }
[@@deriving sexp_of, equal]

let unknown =
  { session_id = 0L
  ; first_update_id = None
  ; last_update_id = None
  ; coverage = None
  ; origin = None
  ; rule = None
  ; snapshot = false
  ; includes_rpi = false
  ; capped = false
  }
;;
