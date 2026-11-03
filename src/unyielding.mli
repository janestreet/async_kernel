open! Core

(** [unyielding f] is the same as [f ()], except that it constrains [f] to mode
    [unyielding]. This means that it may not perform any algebraic effects - either
    directly, or via closing over some function which performs algebraic effects. Its
    primary utility is in annotating that some section of code is a "critical section" -
    e.g., that it contains nonatomic / unsynchronized mutation of shared mutable state,
    and hence must not yield to the Async scheduler.

    For example, in the following code:

    {[
      let global_ref = ref 0

      let some_higher_order_function f =
        unyielding (fun () ->
          let prev = !global_ref in
          let new_value = f () in
          global_ref := new_value)
        [@nontail]
      ;;
    ]}

    We use [unyielding] to assert that we never yield to the Async scheduler, because
    doing so might cause us to reentrantly access or modify the [global_ref] after reading
    from it, before writing the new vaule. Note that in this case it is equivalent to
    annotate [f] as [@ local unyielding]; the main use of this function is annotating
    large blocks of code defensively against future modifications. *)
val unyielding : ('a : value_or_null). (unit -> 'a) @ local once unyielding -> 'a
