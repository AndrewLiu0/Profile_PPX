(* A separate compilation unit for the showcase's cross-module acts:
   types declared HERE and constructed both here and in showcase.ml
   report under [Shapes.*] either way, because types are identified by
   their declaration, not by where the literal happens to be written -
   [assortment] leans on this so its table isn't every row prefixed
   [Showcase]. *)

type vec =
  { x : float
  ; y : float
  ; z : float
  }

let vec_of i = { x = float_of_int i; y = 0.; z = 1. }

module Quat = struct
  type t =
    { qx : float
    ; qy : float
    ; qz : float
    ; qw : float
    }
end
