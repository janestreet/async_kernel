open! Core
open! Import

type ('a, 'k) inner = ('a, 'k) Types.External_job.inner =
  { execution_context : Execution_context.t
  ; f : 'k Capsule.Access.t * 'a -> unit
  ; a : 'a
  }

type 'k t' = 'k Types.External_job.t' = T : ('a, 'k) inner -> 'k t' [@@unboxed]
type 'k t = ('k t', 'k) Capsule.Data.t [@@deriving sexp_of] [@@sexp.phantom: 'k]

module Encapsulated : sig
  val create
    :  execution_context:(Execution_context.t, 'k) Capsule.Data.t
    -> f:('k Capsule.Access.t * 'a -> unit, 'k) Capsule.Data.t
    -> a:('a, 'k) Capsule.Data.t
    -> 'k t
end
