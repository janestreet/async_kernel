open! Core
open! Import
include Types.Ivar

let create_with_cell (type a : value_or_null) (cell : (a, Types.Cell.any) Types.Cell.t)
  : a t
  =
  { cell }
;;

let create (type a : value_or_null) () : a t = create_with_cell Types.Cell.Empty

let create_full (type a : value_or_null) (a : a) =
  (* We allocate an immutable ivar and then cast it to a mutable ivar. The immutability
     allows OCaml to statically allocate the ivar if [a] is constant. This cast is safe
     because a full ivar is never mutated. We also believe that we will not trigger
     flambda to spuriously repor warning 59, mutation of known immutable data. All
     mutations of an ivar cell, i.e. [foo.cell <- ...], are directly preceded by a
     [match foo.cell] that prevents the [Full] case from reaching the modification. So
     flambda should always eliminate the [foo.cell <- ...] of a constant [Full] ivar, and
     not warn. *)
  (Obj.magic : a Immutable.t -> a t) { cell = Full a }
;;
