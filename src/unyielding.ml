open! Core

let[@inline] unyielding f = (f [@inlined hint]) ()
