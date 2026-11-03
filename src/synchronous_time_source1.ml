open! Core
open! Import
include Synchronous_time_source0
open T1

type handle_exn =
  | Send_to_monitor
  | Track of { advance_errors : Error.t list ref }

let run_fired_events t ~(handle_exn @ local) =
  let current_execution_context = t.scheduler.current_execution_context in
  while
    match%optional (t.fired_events : Event.Option.t) with
    | None -> false
    | Some event ->
      (match event.status with
       | Happening_periodic_event | Scheduled | Unscheduled -> assert false
       | Fired ->
         let new_status =
           match event.interval with
           | Null -> (Unscheduled : Event.Status.t)
           | This _ -> (Happening_periodic_event : Event.Status.t)
         in
         remove_from_fired t event ~new_status;
         (* We set the execution context so that [event.callback] runs in the same context
            that was in place when [event] was created. *)
         Scheduler0.set_execution_context t.scheduler event.execution_context;
         (* Any modification of [status] below needs to first check that the event is
            still [Happening_periodic_event]. If the event status is not
            [Happening_periodic_event] then the event's callback must have rescheduled the
            event. In that case, do not set the status or attempt to reschedule a
            repeating event.

            This code could be much simpler if we immediately rescheduled the event before
            running the callback (no need for the Happening_periodic_event state then).
            One reason we don't do that is that we don't want to automatically reschedule
            a periodic event if its callback raises. *)
         (match
            (* If this is the scheduler's time source, and the scheduler got an uncaught
               exn, then we don't want to run any more events. *)
            if not (Scheduler0.is_dead t.scheduler && is_wall_clock t)
            then event.callback ()
          with
          | exception exn ->
            let backtrace = Backtrace.Exn.most_recent () in
            (match handle_exn with
             | Send_to_monitor ->
               Monitor.send_exn
                 event.execution_context.monitor
                 exn
                 ~backtrace:(`This backtrace)
             | Track { advance_errors } ->
               advance_errors
               := Error.of_exn ~backtrace:(`This (Backtrace.to_string backtrace)) exn
                  :: !advance_errors);
            Event.set_status_if ~is:Happening_periodic_event event Unscheduled
          | () ->
            (match event.interval with
             | Null -> Event.set_status_if ~is:Happening_periodic_event event Unscheduled
             | This interval ->
               if Event.Status.equal Happening_periodic_event event.status
               then (
                 (* The event's callback did not reschedule the event. So reschedule the
                    repeating timer based on the last [at] time. *)
                 event.at
                 <- Time_ns.next_multiple
                      ()
                      ~base:event.at
                      ~after:(timing_wheel_now t)
                      ~interval;
                 schedule t event)));
         true)
  do
    ()
  done;
  Scheduler0.set_execution_context t.scheduler current_execution_context
;;

let any_fired_events_to_run t = Event.Option.is_some (t.fired_events : Event.Option.t)

let advance_clock t ~to_ ~handle_exn =
  Timing_wheel.advance_clock t.events ~to_ ~handle_fired:t.handle_fired;
  run_fired_events t ~handle_exn
;;

let advance_clock_stop_at_next_alarm t ~to_ ~handle_exn =
  Timing_wheel.advance_clock_stop_at_next_alarm t.events ~to_ ~handle_fired:t.handle_fired;
  run_fired_events t ~handle_exn
;;

let fire_past_alarms t ~handle_exn =
  Timing_wheel.fire_past_alarms t.events ~handle_fired:t.handle_fired;
  run_fired_events t ~handle_exn
;;

let advance_internal t ~to_ ~handle_exn =
  advance_clock t ~to_ ~handle_exn;
  fire_past_alarms t ~handle_exn
;;

let advance_internal_stop_at_next_alarm t ~to_ ~handle_exn =
  advance_clock_stop_at_next_alarm t ~to_ ~handle_exn;
  fire_past_alarms t ~handle_exn
;;

include struct
  (* The [advance_by_alarms*] and [advance_directly*] functions collect event errors
     rather than sending them to the monitor. *)

  open struct
    let handle_exn ~advance_errors = exclave_ Track { advance_errors }

    let prepare_to_advance t = exclave_
      if t.am_advancing
      then
        raise_s
          [%sexp "cannot call [advance_by_alarms] or [advance_directly] from callback"];
      t.am_advancing <- true;
      let advance_errors = stack_ (ref []) in
      run_fired_events t ~handle_exn:(handle_exn ~advance_errors);
      advance_errors
    ;;

    let finish_advancing t ~advance_errors =
      t.am_advancing <- false;
      match !advance_errors with
      | [] -> Ok ()
      | errors -> Error (Error.of_list errors)
    ;;
  end

  let advance_by_alarms t ~to_ =
    let advance_errors = prepare_to_advance t in
    while Time_ns.( < ) (Timing_wheel.now t.events) to_ do
      advance_internal_stop_at_next_alarm t ~to_ ~handle_exn:(handle_exn ~advance_errors)
    done;
    finish_advancing t ~advance_errors [@nontail]
  ;;

  let advance_by_alarms_by t by = advance_by_alarms t ~to_:(Time_ns.after (now t) by)

  let advance_by_max_alarms_in_each_timing_wheel_interval t ~to_ =
    let advance_errors = prepare_to_advance t in
    let continue = ref true in
    while !continue do
      if Timing_wheel.is_empty t.events
      then continue := false
      else (
        let next_alarm_fires_at = Timing_wheel.next_alarm_fires_at_exn t.events in
        if Time_ns.( >= ) next_alarm_fires_at to_
        then continue := false
        else
          (* We use the actual alarm time, rather than [next_alarm_fires_at], so as not to
             expose (or accumulate errors associated with) the precision of
             [Timing_wheel]. *)
          advance_internal
            t
            ~to_:(Timing_wheel.max_alarm_time_in_min_interval_exn t.events)
            ~handle_exn:(handle_exn ~advance_errors))
    done;
    advance_internal t ~to_ ~handle_exn:(handle_exn ~advance_errors);
    finish_advancing t ~advance_errors [@nontail]
  ;;

  let advance_directly t ~to_ =
    let advance_errors = prepare_to_advance t in
    advance_internal t ~to_ ~handle_exn:(handle_exn ~advance_errors);
    finish_advancing t ~advance_errors [@nontail]
  ;;

  let advance_directly_by t by = advance_directly t ~to_:(Time_ns.after (now t) by)
end

include struct
  open struct
    let handle_exn = Send_to_monitor
  end

  let advance_clock = [%eta advance_clock __ ~to_:__ ~handle_exn]

  let advance_clock_stop_at_next_alarm =
    [%eta advance_clock_stop_at_next_alarm __ ~to_:__ ~handle_exn]
  ;;

  let fire_past_alarms = [%eta fire_past_alarms __ ~handle_exn]
  let advance_internal = [%eta advance_internal __ ~to_:__ ~handle_exn]

  let advance_internal_stop_at_next_alarm =
    [%eta advance_internal_stop_at_next_alarm __ ~to_:__ ~handle_exn]
  ;;
end

let duration_of t f =
  let start = now t in
  let result = f () in
  let duration = Time_ns.diff (now t) start in
  result, duration
;;

let max_alarm_time_in_min_timing_wheel_interval t =
  Timing_wheel.max_alarm_time_in_min_interval t.events
;;
