open Core

type t =
  { mutable runs : int
  ; mutable nanos : Int63.t
  }

let create () = { runs = 0; nanos = Int63.zero }
