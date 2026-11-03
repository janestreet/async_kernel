@@ portable

open! Core
open! Import

type ('a, 'k) inner = ('a, 'k) Types.External_job.inner =
  { execution_context : Execution_context.t @@ aliased many
  ; f : #('k Capsule.Access.t * 'a) @ unique -> unit
  ; a : 'a @@ many
  }

type 'k t' = 'k Types.External_job.t' = T : ('a, 'k) inner -> 'k t' [@@unboxed]

type 'k t : value mod contended portable = ('k t', 'k) Capsule.Data.t
[@@deriving sexp_of] [@@sexp.phantom: 'k]

module Encapsulated : sig
  val create
    :  execution_context:(Execution_context.t, 'k) Capsule.Data.t
    -> f:(#('k Capsule.Access.t * 'a) @ unique -> unit, 'k) Capsule.Data.t @ once
    -> a:('a, 'k) Capsule.Data.t @ unique
    -> 'k t @ once unique
end
