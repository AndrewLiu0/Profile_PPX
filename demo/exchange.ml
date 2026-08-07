(* A third compilation unit, so [assortment]'s type table isn't a
   two-file story either: these report under [Exchange.*] the same way
   shapes.ml's types report under [Shapes.*] - declaration location,
   not source file count, is what the report keys on. *)

module Currency = struct
  type t = { iso_code : int }
end
(* 1 word *)

module Leg = struct
  type t =
    { price : float
    ; qty : float
    }
end
(* 2 words, Record_float - one side of a multi-leg trade *)

module Counterparty = struct
  type t =
    { id : int
    ; credit_rating : int
    ; exposure_limit : int
    }
end
(* 3 words *)
