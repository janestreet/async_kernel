open! Core
open! Import

module Make (M : sig
    type 'k t
  end) =
struct
  module T = struct
    type 'k unpacked =
      { access : 'k Capsule.Access.t
      ; value : 'k M.t
      }

    type t = P : _ unpacked -> t [@@unboxed]
  end

  module Commute = struct
    module Packed_in_data = struct
      type packed = T.t = P : _ T.unpacked -> packed [@@unboxed]

      (* See comment on [commute] below for why this extra boxing is present *)
      type 'k t = T of (packed, 'k) Capsule.Prim.Data.t [@@boxed]
    end

    module Data_in_packed = struct
      (* We only create values with these constructors via magic, which the compiler
         doesn't consider "using" the constructor. *)
      [@@@warning "-unused-constructor"]

      type ('k1, 'k2) unpacked = T of ('k1 T.unpacked, 'k2) Capsule.Prim.Data.t
      [@@boxed]

      type 'k t = P : (_, 'k) unpacked -> 'k t [@@unboxed]
    end

    (* Type soundness (in particular, w.r.t. capsules):
       - A [Packed_in_data.t] is equivalent to [λk1. (∃k2. k2 t, k1) Data.t]
       - A [Data_in_packed.t] is equivalent to [λk1. ∃k2. (k2 t, k1) Data.t]
       - All we are doing with [commute] is pulling the existential quantifier out through
         the [Capsule.Data.t], which is sound
         - immutable algebraic data structures are allowed to flow through
           [Capsule.Data.t]
         - this is why [both], [fst], [snd], and [idx] within [Capsule.Data] are all sound

       Correctness of runtime representation:
       - A [('a, _) Data.t] is just a ['a] at runtime
       - ['k Packed_in_data.t] is then [T (P ('k t))], where [T] is boxed and [P] is
         unboxed
       - ['k Data_in_packed.t] is then [P (T ('k t))], where [T] is boxed and [P] is
         unboxed
       - These two have the same runtime representation, so the ["%identity"] is safe here
    *)
    external commute : 'k Packed_in_data.t -> 'k Data_in_packed.t = "%identity"
  end

  include T

  module Project = struct
    external magic_apply_in_capsule
      :  ('a, 'k) Capsule.Data.t
      -> pure_f:('a -> 'b)
      -> ('b, 'k) Capsule.Prim.Data.t
      = "%revapply"

    let access t_data = magic_apply_in_capsule t_data ~pure_f:(fun t -> t.access)
    let value t_data = magic_apply_in_capsule t_data ~pure_f:(fun t -> t.value)
  end

  let extract_value_within_capsule (type k) (t : (t, k) Capsule.Prim.Data.t)
    : (k M.t, k) Capsule.Prim.Data.t
    =
    let (P (T t_data)) = Commute.commute (T t) in
    let Equal = Capsule.Prim.Data.unify_access (Project.access t_data) in
    Project.value t_data
  ;;
end
