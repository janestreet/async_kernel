open! Core
include Synchronous_time_source1

let create = Scheduler1.create_time_source
let wall_clock = Scheduler1.wall_clock
