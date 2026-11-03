open! Core
open! Import

(** An [Implicit_capsule.M(T)] represents a value ['k T.t] which is in capsule ['k]
    itself. Doing this allows encapsulated data within the ['k T.t] to be unwrapped.

    We've abstracted the type out here as the reasoning behind the soundness of
    [extract_value_within_capsule] is a bit subtle. *)

module Make (M : sig
    type 'k t
  end) : sig
  @@ portable
  type 'k unpacked =
    { access : 'k Capsule.Access.t
    ; value : 'k M.t
    }

  type t = P : _ unpacked -> t [@@unboxed]

  val extract_value_within_capsule : (t, 'k) Capsule.Data.t -> ('k M.t, 'k) Capsule.Data.t
end
