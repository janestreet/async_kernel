@@ portable

open! Core
open! Import

include module type of struct
  include Types.Ivar
end

[@@@implicit_kind: ('a : value_or_null)]

val create_with_cell : ('a, Types.Cell.any) Types.Cell.t -> 'a t
val create : unit -> 'a t
val create_full : 'a -> 'a t
