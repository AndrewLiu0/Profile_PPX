(* The record-counting showcase: one profiled function per capability,
   sized so every number on the shelf is round enough to read aloud.

     dune build @check
     dune exec type_table/bin/main.exe -- -o type_table.json
     PROFILE_QUIET=1 PROFILE_TRACE=$PWD/babel_trace.json \
       PROFILE_TYPE_TABLE=$PWD/type_table.json dune exec demo/showcase.exe
     viewer/serve.sh

   Quota: the default time budget (Defaults.quota_secs), so each act
   is measured across many geometrically growing batches. The per-type
   tables show WINDOW TOTALS - n constructions per run times the
   window's runs - so the absolute numbers scale with the machine; the
   SHARES are what stay fixed, and every row divides evenly by n.
   Each act clears [sink] on entry: values still escape through [keep]
   (an unescaped record gets stack-allocated and never reaches the
   heap books), but the previous call's crop becomes garbage that the
   bracket-end collection sweeps - retention stays one call's worth
   instead of compounding across thousands of batches. [keep]'s cons
   cells (2 words per kept value) are part of the books' unattributed
   remainder, by design: list machinery, not records. *)

type token =
  { id : int
  ; weight : int
  }
(* 2 words *)

type label = { tag : int } (* 1 word *)

(* Same-named types in sibling modules: the report must never merge
   them. Declaration-keyed naming shows Red.mark and Blue.mark. *)
module Red = struct
  type mark = { v : int }
end

module Blue = struct
  type mark =
    { v : float
    ; w : float
    }
end

(* An inline record: `A { seq; len }` is ONE block (the constructor IS
   the record), and the ppx must wrap outside the constructor or this
   type would not even compile. Reported as [packet.A], 2 words. *)
type packet = A of { seq : int; len : int }

(* Zero-cost abstractions, proven zero: both compile to the bare field
   and allocate nothing - counted, and priced at 0 words. *)
type handle = H of { fd : int } [@@unboxed]
type slot = { value : int } [@@unboxed]

(* Two literals below look identically constant. [origin] is immutable,
   so the compiler allocates it once, statically - the report drops it.
   [counter] has a mutable field, so every evaluation must build a
   fresh block - the report keeps it. The typedtree's mutability bit
   makes the call; syntax alone cannot. *)
type origin =
  { ox : int
  ; oy : int
  }

type counter =
  { mutable hits : int
  ; step : int
  }

(* A [with]-update copies the WHOLE record, not the field it names. *)

(* Nesting: outer and inner are separate blocks, counted separately. *)
type wrap =
  { inner : token
  ; extra : int
  }
(* 2 words: a pointer and an int *)

(* A parameterized type: every instantiation aggregates under one row. *)
type 'a box = { payload : 'a } (* 1 word *)

(* ——— the assortment: one module per type (the [Module.t] convention,
   used everywhere else in this project), trading-exchange themed and
   sized to open every histogram bucket a record type alone can reach -
   [bulk_arrays] below extends the histogram far past that ceiling. *)

module Tick = struct
  type t = { price_step : int } [@@unboxed]
end
(* 0 words *)

module Symbol = struct
  type t = { code : int }
end
(* 1 word *)

module Quote = struct
  type t =
    { bid : int
    ; ask : int
    }
end
(* 2 words *)

module Spread = struct
  type t =
    { bid : float
    ; ask : float
    }
end
(* 2 words, Record_float *)

module Ticker = struct
  type t =
    { mutable last_price : int
    ; tick_size : int
    }
end
(* 2 words, mutable - a real ticker's last-price field has to be *)

module Trade = struct
  type t =
    { price : int
    ; qty : int
    ; side : int
    }
end
(* 3 words *)

module Greeks = struct
  type t =
    { delta : float
    ; gamma : float
    ; theta : float
    }
end
(* 3 words, Record_float *)

module Level = struct
  type t =
    { price : int
    ; qty : int
    ; orders : int
    }
end
(* 3 words - one order-book price level *)

module Ohlc = struct
  type t =
    { o : int
    ; h : int
    ; l : int
    ; c : int
    }
end
(* 4 words *)

module Book_top = struct
  type t =
    { bid_px : int
    ; bid_qty : int
    ; ask_px : int
    ; ask_qty : int
    }
end
(* 4 words - top-of-book snapshot *)

module Fill = struct
  type t =
    { price : int
    ; qty : int
    ; fee : int
    ; venue : int
    ; ts : int
    }
end
(* 5 words *)

module Order = struct
  type t =
    { id : int
    ; price : float
    ; qty : int
    ; stop : float
    ; side : int
    ; limit_px : float
    }
end
(* 6 words, Record_boxed (int and float mixed) *)

module Portfolio = struct
  type t =
    { equities : int
    ; bonds : int
    ; options : int
    ; futures : int
    ; cash : int
    ; margin : int
    }
end
(* 6 words *)

module Instrument = struct
  type t =
    { symbol_id : int
    ; exchange_id : int
    ; tick_size : int
    ; lot_size : int
    ; expiry : int
    ; strike : int
    ; multiplier : int
    ; sector : int
    }
end
(* 8 words *)

module Settlement = struct
  type t =
    { leg0 : int
    ; leg1 : int
    ; leg2 : int
    ; leg3 : int
    ; leg4 : int
    ; leg5 : int
    ; leg6 : int
    ; leg7 : int
    ; leg8 : int
    ; leg9 : int
    ; leg10 : int
    ; leg11 : int
    }
end
(* 12 words *)

module Market_data = struct
  type t =
    { tick0 : int
    ; tick1 : int
    ; tick2 : int
    ; tick3 : int
    ; tick4 : int
    ; tick5 : int
    ; tick6 : int
    ; tick7 : int
    ; tick8 : int
    ; tick9 : int
    ; tick10 : int
    ; tick11 : int
    ; tick12 : int
    ; tick13 : int
    ; tick14 : int
    ; tick15 : int
    }
end
(* 16 words *)

module Audit_trail = struct
  type t =
    { event0 : int
    ; event1 : int
    ; event2 : int
    ; event3 : int
    ; event4 : int
    ; event5 : int
    ; event6 : int
    ; event7 : int
    ; event8 : int
    ; event9 : int
    ; event10 : int
    ; event11 : int
    ; event12 : int
    ; event13 : int
    ; event14 : int
    ; event15 : int
    ; event16 : int
    ; event17 : int
    ; event18 : int
    ; event19 : int
    ; event20 : int
    ; event21 : int
    ; event22 : int
    ; event23 : int
    }
end
(* 24 words *)

module Statement = struct
  type t =
    { line0 : int
    ; line1 : int
    ; line2 : int
    ; line3 : int
    ; line4 : int
    ; line5 : int
    ; line6 : int
    ; line7 : int
    ; line8 : int
    ; line9 : int
    ; line10 : int
    ; line11 : int
    ; line12 : int
    ; line13 : int
    ; line14 : int
    ; line15 : int
    ; line16 : int
    ; line17 : int
    ; line18 : int
    ; line19 : int
    ; line20 : int
    ; line21 : int
    ; line22 : int
    ; line23 : int
    ; line24 : int
    ; line25 : int
    ; line26 : int
    ; line27 : int
    ; line28 : int
    ; line29 : int
    ; line30 : int
    ; line31 : int
    ; line32 : int
    ; line33 : int
    ; line34 : int
    ; line35 : int
    ; line36 : int
    ; line37 : int
    ; line38 : int
    ; line39 : int
    ; line40 : int
    ; line41 : int
    ; line42 : int
    ; line43 : int
    ; line44 : int
    ; line45 : int
    ; line46 : int
    ; line47 : int
    }
end
(* 48 words *)

module Risk_report = struct
  type t =
    { metric0 : int
    ; metric1 : int
    ; metric2 : int
    ; metric3 : int
    ; metric4 : int
    ; metric5 : int
    ; metric6 : int
    ; metric7 : int
    ; metric8 : int
    ; metric9 : int
    ; metric10 : int
    ; metric11 : int
    ; metric12 : int
    ; metric13 : int
    ; metric14 : int
    ; metric15 : int
    ; metric16 : int
    ; metric17 : int
    ; metric18 : int
    ; metric19 : int
    ; metric20 : int
    ; metric21 : int
    ; metric22 : int
    ; metric23 : int
    ; metric24 : int
    ; metric25 : int
    ; metric26 : int
    ; metric27 : int
    ; metric28 : int
    ; metric29 : int
    ; metric30 : int
    ; metric31 : int
    ; metric32 : int
    ; metric33 : int
    ; metric34 : int
    ; metric35 : int
    ; metric36 : int
    ; metric37 : int
    ; metric38 : int
    ; metric39 : int
    ; metric40 : int
    ; metric41 : int
    ; metric42 : int
    ; metric43 : int
    ; metric44 : int
    ; metric45 : int
    ; metric46 : int
    ; metric47 : int
    ; metric48 : int
    ; metric49 : int
    ; metric50 : int
    ; metric51 : int
    ; metric52 : int
    ; metric53 : int
    ; metric54 : int
    ; metric55 : int
    ; metric56 : int
    ; metric57 : int
    ; metric58 : int
    ; metric59 : int
    ; metric60 : int
    ; metric61 : int
    ; metric62 : int
    ; metric63 : int
    ; metric64 : int
    ; metric65 : int
    ; metric66 : int
    ; metric67 : int
    ; metric68 : int
    ; metric69 : int
    ; metric70 : int
    ; metric71 : int
    ; metric72 : int
    ; metric73 : int
    ; metric74 : int
    ; metric75 : int
    ; metric76 : int
    ; metric77 : int
    ; metric78 : int
    ; metric79 : int
    ; metric80 : int
    ; metric81 : int
    ; metric82 : int
    ; metric83 : int
    ; metric84 : int
    ; metric85 : int
    ; metric86 : int
    ; metric87 : int
    ; metric88 : int
    ; metric89 : int
    ; metric90 : int
    ; metric91 : int
    ; metric92 : int
    ; metric93 : int
    ; metric94 : int
    ; metric95 : int
    }
end
(* 96 words *)

module Clearing_record = struct
  type t =
    { f0 : int
    ; f1 : int
    ; f2 : int
    ; f3 : int
    ; f4 : int
    ; f5 : int
    ; f6 : int
    ; f7 : int
    ; f8 : int
    ; f9 : int
    ; f10 : int
    ; f11 : int
    ; f12 : int
    ; f13 : int
    ; f14 : int
    ; f15 : int
    ; f16 : int
    ; f17 : int
    ; f18 : int
    ; f19 : int
    ; f20 : int
    ; f21 : int
    ; f22 : int
    ; f23 : int
    ; f24 : int
    ; f25 : int
    ; f26 : int
    ; f27 : int
    ; f28 : int
    ; f29 : int
    ; f30 : int
    ; f31 : int
    ; f32 : int
    ; f33 : int
    ; f34 : int
    ; f35 : int
    ; f36 : int
    ; f37 : int
    ; f38 : int
    ; f39 : int
    ; f40 : int
    ; f41 : int
    ; f42 : int
    ; f43 : int
    ; f44 : int
    ; f45 : int
    ; f46 : int
    ; f47 : int
    ; f48 : int
    ; f49 : int
    ; f50 : int
    ; f51 : int
    ; f52 : int
    ; f53 : int
    ; f54 : int
    ; f55 : int
    ; f56 : int
    ; f57 : int
    ; f58 : int
    ; f59 : int
    ; f60 : int
    ; f61 : int
    ; f62 : int
    ; f63 : int
    ; f64 : int
    ; f65 : int
    ; f66 : int
    ; f67 : int
    ; f68 : int
    ; f69 : int
    ; f70 : int
    ; f71 : int
    ; f72 : int
    ; f73 : int
    ; f74 : int
    ; f75 : int
    ; f76 : int
    ; f77 : int
    ; f78 : int
    ; f79 : int
    ; f80 : int
    ; f81 : int
    ; f82 : int
    ; f83 : int
    ; f84 : int
    ; f85 : int
    ; f86 : int
    ; f87 : int
    ; f88 : int
    ; f89 : int
    ; f90 : int
    ; f91 : int
    ; f92 : int
    ; f93 : int
    ; f94 : int
    ; f95 : int
    ; f96 : int
    ; f97 : int
    ; f98 : int
    ; f99 : int
    ; f100 : int
    ; f101 : int
    ; f102 : int
    ; f103 : int
    ; f104 : int
    ; f105 : int
    ; f106 : int
    ; f107 : int
    ; f108 : int
    ; f109 : int
    ; f110 : int
    ; f111 : int
    ; f112 : int
    ; f113 : int
    ; f114 : int
    ; f115 : int
    ; f116 : int
    ; f117 : int
    ; f118 : int
    ; f119 : int
    ; f120 : int
    ; f121 : int
    ; f122 : int
    ; f123 : int
    ; f124 : int
    ; f125 : int
    ; f126 : int
    ; f127 : int
    ; f128 : int
    ; f129 : int
    ; f130 : int
    ; f131 : int
    ; f132 : int
    ; f133 : int
    ; f134 : int
    ; f135 : int
    ; f136 : int
    ; f137 : int
    ; f138 : int
    ; f139 : int
    ; f140 : int
    ; f141 : int
    ; f142 : int
    ; f143 : int
    ; f144 : int
    ; f145 : int
    ; f146 : int
    ; f147 : int
    ; f148 : int
    ; f149 : int
    ; f150 : int
    ; f151 : int
    ; f152 : int
    ; f153 : int
    ; f154 : int
    ; f155 : int
    ; f156 : int
    ; f157 : int
    ; f158 : int
    ; f159 : int
    ; f160 : int
    ; f161 : int
    ; f162 : int
    ; f163 : int
    ; f164 : int
    ; f165 : int
    ; f166 : int
    ; f167 : int
    ; f168 : int
    ; f169 : int
    ; f170 : int
    ; f171 : int
    ; f172 : int
    ; f173 : int
    ; f174 : int
    ; f175 : int
    ; f176 : int
    ; f177 : int
    ; f178 : int
    ; f179 : int
    ; f180 : int
    ; f181 : int
    ; f182 : int
    ; f183 : int
    ; f184 : int
    ; f185 : int
    ; f186 : int
    ; f187 : int
    ; f188 : int
    ; f189 : int
    ; f190 : int
    ; f191 : int
    }
end
(* 192 words *)

let sink : Obj.t list ref = ref []
let keep v = sink := Obj.repr v :: !sink

(* ——— the acts ——— *)

(* 3 tokens + 2 labels per iteration: 6 words vs 2 words = a 75% / 25%
   share split in the per-type table. *)
let%profile mixture n =
  sink := [];
  for i = 1 to n do
    keep { id = i; weight = 1 };
    keep { id = i; weight = 2 };
    keep { id = i; weight = 3 };
    keep { tag = i };
    keep { tag = -i }
  done;
  List.length !sink
;;

(* [Shapes.vec] declared over there, constructed on both sides of the
   module boundary - one row, two sites, same type. *)
let%profile cross_module n =
  sink := [];
  for i = 1 to n do
    keep (Shapes.vec_of i);
    let v : Shapes.vec = { x = float_of_int i; y = 2.; z = 3. } in
    keep v
  done;
  List.length !sink
;;

let%profile same_name_twins n =
  sink := [];
  for i = 1 to n do
    keep { Red.v = i };
    keep { Blue.v = float_of_int i; w = 2. }
  done;
  List.length !sink
;;

let%profile inline_packets n =
  sink := [];
  for i = 1 to n do
    keep (A { seq = i; len = 2 })
  done;
  List.length !sink
;;

let%profile zero_cost n =
  sink := [];
  for i = 1 to n do
    keep (H { fd = i });
    keep { value = i }
  done;
  List.length !sink
;;

let%profile static_vs_mutable n =
  sink := [];
  for _ = 1 to n do
    keep { ox = 1; oy = 2 };
    (* immutable constant: static, dropped *)
    keep { hits = 0; step = 1 } (* mutable: fresh every time, kept *)
  done;
  List.length !sink
;;

let%profile with_update_copies n =
  sink := [];
  let base = { ox = 0; oy = 0 } in
  for i = 1 to n do
    keep { base with ox = i } (* counted at origin's full 2 words *)
  done;
  List.length !sink
;;

let%profile nested n =
  sink := [];
  for i = 1 to n do
    keep { inner = { id = i; weight = 1 }; extra = 2 }
  done;
  List.length !sink
;;

let%profile boxes n =
  sink := [];
  for i = 1 to n do
    keep { payload = i };
    keep { payload = i * 2 }
  done;
  List.length !sink
;;

let bulk_sizes = [| 400; 800; 1_600; 3_200; 6_400; 12_800; 25_600; 51_200; 100_000 |]

(* Nine one-time bucket sizes - NOT record types, so none of these appear
   in the type table below - built once per call, outside the per-[i]
   loop: [assortment] runs [i] from 1 to n, and multiplying these
   ~185,000 words by n would dwarf every record type's share instead of
   merely extending the histogram past them. [reps] carries the same
   1-to-9 multiplier the record types draw below, one per bucket, so
   MAJOR ALLOCATIONS varies bucket to bucket instead of every row
   reading an identical, machine-picked 3. Each array is still a
   genuine [Gc.Memprof] sample like any other block, so the histogram
   carries them straight through 257w to 131,072w - exactly the books'
   unattributed gap [the_gap] already demonstrates, just at a scale
   that fills in every bucket above what any hand-written record type
   could reach. *)
let bulk_arrays n reps =
  List.concat
    (List.init (Array.length bulk_sizes) (fun idx ->
       List.init reps.(idx) (fun _ -> Array.init bulk_sizes.(idx) (fun j -> n + j))))
;;

(* One of every module above, per iteration - 25 record types across
   three files (Showcase, Shapes, Exchange), plus nine one-time arrays
   that extend the histogram far past any single record type's reach.
   Renamed away from the earlier size-mechanical names (Nil, Solo,
   Duo, ...) to a trading-exchange vocabulary - the words differ, the
   word COUNTS (the thing the report actually measures) are unchanged.

   Each type's per-iteration count is a multiplier drawn once, before
   the loop, uniformly from 1 to 9 - ALLOCS differs type to type
   instead of every row reading an identical, machine-picked n. The
   nine bulk-array buckets draw the same multiplier, once per bucket,
   for the same reason. *)
let%profile assortment n =
  sink := [];
  let repeat k f =
    for _ = 1 to k do
      f ()
    done
  in
  let multiplier () = 1 + Random.int 9 in
  let k = Array.init 25 (fun _ -> multiplier ()) in
  let bulk_reps = Array.init (Array.length bulk_sizes) (fun _ -> multiplier ()) in
  List.iter keep (bulk_arrays n bulk_reps);
  for i = 1 to n do
    repeat k.(0) (fun () -> keep { Tick.price_step = i });
    repeat k.(1) (fun () -> keep { Symbol.code = i });
    repeat k.(2) (fun () -> keep { Quote.bid = i; ask = i });
    repeat k.(3) (fun () -> keep { Spread.bid = float_of_int i; ask = float_of_int i });
    repeat k.(4) (fun () -> keep { Ticker.last_price = i; tick_size = 1 });
    repeat k.(5) (fun () -> keep { Trade.price = i; qty = i; side = i land 1 });
    repeat k.(6) (fun () ->
      keep { Greeks.delta = float_of_int i; gamma = 0.; theta = 0. });
    repeat k.(7) (fun () -> keep { Level.price = i; qty = i; orders = i land 0xff });
    repeat k.(8) (fun () -> keep { Ohlc.o = i; h = i; l = i; c = i });
    repeat k.(9) (fun () ->
      keep { Book_top.bid_px = i; bid_qty = i; ask_px = i; ask_qty = i });
    repeat k.(10) (fun () -> keep { Fill.price = i; qty = i; fee = 0; venue = 1; ts = i });
    repeat k.(11) (fun () ->
      keep
        { Order.id = i
        ; price = float_of_int i
        ; qty = i
        ; stop = 0.
        ; side = i land 1
        ; limit_px = float_of_int i
        });
    repeat k.(12) (fun () ->
      keep
        { Portfolio.equities = i
        ; bonds = i
        ; options = i
        ; futures = i
        ; cash = i
        ; margin = i
        });
    repeat k.(13) (fun () ->
      keep
        { Instrument.symbol_id = i
        ; exchange_id = 1
        ; tick_size = 1
        ; lot_size = 100
        ; expiry = i
        ; strike = i
        ; multiplier = 1
        ; sector = i land 0xf
        });

    repeat k.(14) (fun () ->
      keep
        { Settlement.leg0 = i; leg1 = i; leg2 = i; leg3 = i; leg4 = i; leg5 = i; leg6 = i;
        leg7 = i; leg8 = i; leg9 = i; leg10 = i; leg11 = i;
        });

    repeat k.(15) (fun () ->
      keep
        { Market_data.tick0 = i; tick1 = i; tick2 = i; tick3 = i; tick4 = i; tick5 = i;
        tick6 = i; tick7 = i; tick8 = i; tick9 = i; tick10 = i; tick11 = i; tick12 = i;
        tick13 = i; tick14 = i; tick15 = i;
        });

    repeat k.(16) (fun () ->
      keep
        { Audit_trail.event0 = i; event1 = i; event2 = i; event3 = i; event4 = i;
        event5 = i; event6 = i; event7 = i; event8 = i; event9 = i; event10 = i;
        event11 = i; event12 = i; event13 = i; event14 = i; event15 = i; event16 = i;
        event17 = i; event18 = i; event19 = i; event20 = i; event21 = i; event22 = i;
        event23 = i;
        });

    repeat k.(17) (fun () ->
      keep
        { Statement.line0 = i; line1 = i; line2 = i; line3 = i; line4 = i; line5 = i;
        line6 = i; line7 = i; line8 = i; line9 = i; line10 = i; line11 = i; line12 = i;
        line13 = i; line14 = i; line15 = i; line16 = i; line17 = i; line18 = i;
        line19 = i; line20 = i; line21 = i; line22 = i; line23 = i; line24 = i;
        line25 = i; line26 = i; line27 = i; line28 = i; line29 = i; line30 = i;
        line31 = i; line32 = i; line33 = i; line34 = i; line35 = i; line36 = i;
        line37 = i; line38 = i; line39 = i; line40 = i; line41 = i; line42 = i;
        line43 = i; line44 = i; line45 = i; line46 = i; line47 = i;
        });

    repeat k.(18) (fun () ->
      keep
        { Risk_report.metric0 = i; metric1 = i; metric2 = i; metric3 = i; metric4 = i;
        metric5 = i; metric6 = i; metric7 = i; metric8 = i; metric9 = i; metric10 = i;
        metric11 = i; metric12 = i; metric13 = i; metric14 = i; metric15 = i;
        metric16 = i; metric17 = i; metric18 = i; metric19 = i; metric20 = i;
        metric21 = i; metric22 = i; metric23 = i; metric24 = i; metric25 = i;
        metric26 = i; metric27 = i; metric28 = i; metric29 = i; metric30 = i;
        metric31 = i; metric32 = i; metric33 = i; metric34 = i; metric35 = i;
        metric36 = i; metric37 = i; metric38 = i; metric39 = i; metric40 = i;
        metric41 = i; metric42 = i; metric43 = i; metric44 = i; metric45 = i;
        metric46 = i; metric47 = i; metric48 = i; metric49 = i; metric50 = i;
        metric51 = i; metric52 = i; metric53 = i; metric54 = i; metric55 = i;
        metric56 = i; metric57 = i; metric58 = i; metric59 = i; metric60 = i;
        metric61 = i; metric62 = i; metric63 = i; metric64 = i; metric65 = i;
        metric66 = i; metric67 = i; metric68 = i; metric69 = i; metric70 = i;
        metric71 = i; metric72 = i; metric73 = i; metric74 = i; metric75 = i;
        metric76 = i; metric77 = i; metric78 = i; metric79 = i; metric80 = i;
        metric81 = i; metric82 = i; metric83 = i; metric84 = i; metric85 = i;
        metric86 = i; metric87 = i; metric88 = i; metric89 = i; metric90 = i;
        metric91 = i; metric92 = i; metric93 = i; metric94 = i; metric95 = i;
        });

    repeat k.(19) (fun () ->
      keep
        { Clearing_record.f0 = i; f1 = i; f2 = i; f3 = i; f4 = i; f5 = i; f6 = i; f7 = i;
        f8 = i; f9 = i; f10 = i; f11 = i; f12 = i; f13 = i; f14 = i; f15 = i; f16 = i;
        f17 = i; f18 = i; f19 = i; f20 = i; f21 = i; f22 = i; f23 = i; f24 = i; f25 = i;
        f26 = i; f27 = i; f28 = i; f29 = i; f30 = i; f31 = i; f32 = i; f33 = i; f34 = i;
        f35 = i; f36 = i; f37 = i; f38 = i; f39 = i; f40 = i; f41 = i; f42 = i; f43 = i;
        f44 = i; f45 = i; f46 = i; f47 = i; f48 = i; f49 = i; f50 = i; f51 = i; f52 = i;
        f53 = i; f54 = i; f55 = i; f56 = i; f57 = i; f58 = i; f59 = i; f60 = i; f61 = i;
        f62 = i; f63 = i; f64 = i; f65 = i; f66 = i; f67 = i; f68 = i; f69 = i; f70 = i;
        f71 = i; f72 = i; f73 = i; f74 = i; f75 = i; f76 = i; f77 = i; f78 = i; f79 = i;
        f80 = i; f81 = i; f82 = i; f83 = i; f84 = i; f85 = i; f86 = i; f87 = i; f88 = i;
        f89 = i; f90 = i; f91 = i; f92 = i; f93 = i; f94 = i; f95 = i; f96 = i; f97 = i;
        f98 = i; f99 = i; f100 = i; f101 = i; f102 = i; f103 = i; f104 = i; f105 = i;
        f106 = i; f107 = i; f108 = i; f109 = i; f110 = i; f111 = i; f112 = i; f113 = i;
        f114 = i; f115 = i; f116 = i; f117 = i; f118 = i; f119 = i; f120 = i; f121 = i;
        f122 = i; f123 = i; f124 = i; f125 = i; f126 = i; f127 = i; f128 = i; f129 = i;
        f130 = i; f131 = i; f132 = i; f133 = i; f134 = i; f135 = i; f136 = i; f137 = i;
        f138 = i; f139 = i; f140 = i; f141 = i; f142 = i; f143 = i; f144 = i; f145 = i;
        f146 = i; f147 = i; f148 = i; f149 = i; f150 = i; f151 = i; f152 = i; f153 = i;
        f154 = i; f155 = i; f156 = i; f157 = i; f158 = i; f159 = i; f160 = i; f161 = i;
        f162 = i; f163 = i; f164 = i; f165 = i; f166 = i; f167 = i; f168 = i; f169 = i;
        f170 = i; f171 = i; f172 = i; f173 = i; f174 = i; f175 = i; f176 = i; f177 = i;
        f178 = i; f179 = i; f180 = i; f181 = i; f182 = i; f183 = i; f184 = i; f185 = i;
        f186 = i; f187 = i; f188 = i; f189 = i; f190 = i; f191 = i;
        });

    (* cross-file: declared in shapes.ml, not showcase.ml *)
    repeat k.(20) (fun () -> keep { Shapes.x = float_of_int i; y = 0.; z = 1. });
    repeat k.(21) (fun () ->
      keep { Shapes.Quat.qx = float_of_int i; qy = 0.; qz = 0.; qw = 1. });
    (* cross-file: declared in exchange.ml, not showcase.ml *)
    repeat k.(22) (fun () -> keep { Exchange.Currency.iso_code = i });
    repeat k.(23) (fun () ->
      keep { Exchange.Leg.price = float_of_int i; qty = 1. });
    repeat k.(24) (fun () ->
      keep
        { Exchange.Counterparty.id = i; credit_rating = i land 0xf; exposure_limit = i })
  done;
  List.length !sink
;;

(* Reads every field of every assortment type once (and mutates the
   mutable one), same reason as [checksum]: no warning waivers. The
   nine arrays need no such treatment - they have no named fields to
   go unread, only elements, and [bulk_arrays] itself is exercised by
   [assortment] already. *)
let assortment_checksum () =
  let a = { Tick.price_step = 1 } in
  let b = { Symbol.code = 1 } in
  let c = { Quote.bid = 1; ask = 2 } in
  let d = { Spread.bid = 1.; ask = 2. } in
  let e = { Ticker.last_price = 0; tick_size = 1 } in
  e.Ticker.last_price <- e.last_price + 1;
  let f = { Trade.price = 1; qty = 2; side = 3 } in
  let g = { Greeks.delta = 1.; gamma = 2.; theta = 3. } in
  let h = { Level.price = 1; qty = 2; orders = 3 } in
  let j = { Ohlc.o = 1; h = 2; l = 3; c = 4 } in
  let kk = { Book_top.bid_px = 1; bid_qty = 2; ask_px = 3; ask_qty = 4 } in
  let l = { Fill.price = 1; qty = 2; fee = 3; venue = 4; ts = 5 } in
  let m =
    { Order.id = 1; price = 2.; qty = 3; stop = 4.; side = 5; limit_px = 6. }
  in
  let o =
    { Portfolio.equities = 1; bonds = 2; options = 3; futures = 4; cash = 5; margin = 6 }
  in
  let p =
    { Instrument.symbol_id = 1
    ; exchange_id = 2
    ; tick_size = 3
    ; lot_size = 4
    ; expiry = 5
    ; strike = 6
    ; multiplier = 7
    ; sector = 8
    }
  in

  let v_settlement =
    { Settlement.leg0 = 1; leg1 = 1; leg2 = 1; leg3 = 1; leg4 = 1; leg5 = 1; leg6 = 1;
        leg7 = 1; leg8 = 1; leg9 = 1; leg10 = 1; leg11 = 1;
    }
  in
  let sum_settlement = v_settlement.Settlement.leg0 + v_settlement.leg1 + v_settlement.leg2 + v_settlement.leg3 + v_settlement.leg4 + v_settlement.leg5 + v_settlement.leg6 + v_settlement.leg7 + v_settlement.leg8 + v_settlement.leg9 + v_settlement.leg10 + v_settlement.leg11 in

  let v_market_data =
    { Market_data.tick0 = 1; tick1 = 1; tick2 = 1; tick3 = 1; tick4 = 1; tick5 = 1;
        tick6 = 1; tick7 = 1; tick8 = 1; tick9 = 1; tick10 = 1; tick11 = 1; tick12 = 1;
        tick13 = 1; tick14 = 1; tick15 = 1;
    }
  in
  let sum_market_data = v_market_data.Market_data.tick0 + v_market_data.tick1 + v_market_data.tick2 + v_market_data.tick3 + v_market_data.tick4 + v_market_data.tick5 + v_market_data.tick6 + v_market_data.tick7 + v_market_data.tick8 + v_market_data.tick9 + v_market_data.tick10 + v_market_data.tick11 + v_market_data.tick12 + v_market_data.tick13 + v_market_data.tick14 + v_market_data.tick15 in

  let v_audit_trail =
    { Audit_trail.event0 = 1; event1 = 1; event2 = 1; event3 = 1; event4 = 1;
        event5 = 1; event6 = 1; event7 = 1; event8 = 1; event9 = 1; event10 = 1;
        event11 = 1; event12 = 1; event13 = 1; event14 = 1; event15 = 1; event16 = 1;
        event17 = 1; event18 = 1; event19 = 1; event20 = 1; event21 = 1; event22 = 1;
        event23 = 1;
    }
  in
  let sum_audit_trail = v_audit_trail.Audit_trail.event0 + v_audit_trail.event1 + v_audit_trail.event2 + v_audit_trail.event3 + v_audit_trail.event4 + v_audit_trail.event5 + v_audit_trail.event6 + v_audit_trail.event7 + v_audit_trail.event8 + v_audit_trail.event9 + v_audit_trail.event10 + v_audit_trail.event11 + v_audit_trail.event12 + v_audit_trail.event13 + v_audit_trail.event14 + v_audit_trail.event15 + v_audit_trail.event16 + v_audit_trail.event17 + v_audit_trail.event18 + v_audit_trail.event19 + v_audit_trail.event20 + v_audit_trail.event21 + v_audit_trail.event22 + v_audit_trail.event23 in

  let v_statement =
    { Statement.line0 = 1; line1 = 1; line2 = 1; line3 = 1; line4 = 1; line5 = 1;
        line6 = 1; line7 = 1; line8 = 1; line9 = 1; line10 = 1; line11 = 1; line12 = 1;
        line13 = 1; line14 = 1; line15 = 1; line16 = 1; line17 = 1; line18 = 1;
        line19 = 1; line20 = 1; line21 = 1; line22 = 1; line23 = 1; line24 = 1;
        line25 = 1; line26 = 1; line27 = 1; line28 = 1; line29 = 1; line30 = 1;
        line31 = 1; line32 = 1; line33 = 1; line34 = 1; line35 = 1; line36 = 1;
        line37 = 1; line38 = 1; line39 = 1; line40 = 1; line41 = 1; line42 = 1;
        line43 = 1; line44 = 1; line45 = 1; line46 = 1; line47 = 1;
    }
  in
  let sum_statement = v_statement.Statement.line0 + v_statement.line1 + v_statement.line2 + v_statement.line3 + v_statement.line4 + v_statement.line5 + v_statement.line6 + v_statement.line7 + v_statement.line8 + v_statement.line9 + v_statement.line10 + v_statement.line11 + v_statement.line12 + v_statement.line13 + v_statement.line14 + v_statement.line15 + v_statement.line16 + v_statement.line17 + v_statement.line18 + v_statement.line19 + v_statement.line20 + v_statement.line21 + v_statement.line22 + v_statement.line23 + v_statement.line24 + v_statement.line25 + v_statement.line26 + v_statement.line27 + v_statement.line28 + v_statement.line29 + v_statement.line30 + v_statement.line31 + v_statement.line32 + v_statement.line33 + v_statement.line34 + v_statement.line35 + v_statement.line36 + v_statement.line37 + v_statement.line38 + v_statement.line39 + v_statement.line40 + v_statement.line41 + v_statement.line42 + v_statement.line43 + v_statement.line44 + v_statement.line45 + v_statement.line46 + v_statement.line47 in

  let v_risk_report =
    { Risk_report.metric0 = 1; metric1 = 1; metric2 = 1; metric3 = 1; metric4 = 1;
        metric5 = 1; metric6 = 1; metric7 = 1; metric8 = 1; metric9 = 1; metric10 = 1;
        metric11 = 1; metric12 = 1; metric13 = 1; metric14 = 1; metric15 = 1;
        metric16 = 1; metric17 = 1; metric18 = 1; metric19 = 1; metric20 = 1;
        metric21 = 1; metric22 = 1; metric23 = 1; metric24 = 1; metric25 = 1;
        metric26 = 1; metric27 = 1; metric28 = 1; metric29 = 1; metric30 = 1;
        metric31 = 1; metric32 = 1; metric33 = 1; metric34 = 1; metric35 = 1;
        metric36 = 1; metric37 = 1; metric38 = 1; metric39 = 1; metric40 = 1;
        metric41 = 1; metric42 = 1; metric43 = 1; metric44 = 1; metric45 = 1;
        metric46 = 1; metric47 = 1; metric48 = 1; metric49 = 1; metric50 = 1;
        metric51 = 1; metric52 = 1; metric53 = 1; metric54 = 1; metric55 = 1;
        metric56 = 1; metric57 = 1; metric58 = 1; metric59 = 1; metric60 = 1;
        metric61 = 1; metric62 = 1; metric63 = 1; metric64 = 1; metric65 = 1;
        metric66 = 1; metric67 = 1; metric68 = 1; metric69 = 1; metric70 = 1;
        metric71 = 1; metric72 = 1; metric73 = 1; metric74 = 1; metric75 = 1;
        metric76 = 1; metric77 = 1; metric78 = 1; metric79 = 1; metric80 = 1;
        metric81 = 1; metric82 = 1; metric83 = 1; metric84 = 1; metric85 = 1;
        metric86 = 1; metric87 = 1; metric88 = 1; metric89 = 1; metric90 = 1;
        metric91 = 1; metric92 = 1; metric93 = 1; metric94 = 1; metric95 = 1;
    }
  in
  let sum_risk_report = v_risk_report.Risk_report.metric0 + v_risk_report.metric1 + v_risk_report.metric2 + v_risk_report.metric3 + v_risk_report.metric4 + v_risk_report.metric5 + v_risk_report.metric6 + v_risk_report.metric7 + v_risk_report.metric8 + v_risk_report.metric9 + v_risk_report.metric10 + v_risk_report.metric11 + v_risk_report.metric12 + v_risk_report.metric13 + v_risk_report.metric14 + v_risk_report.metric15 + v_risk_report.metric16 + v_risk_report.metric17 + v_risk_report.metric18 + v_risk_report.metric19 + v_risk_report.metric20 + v_risk_report.metric21 + v_risk_report.metric22 + v_risk_report.metric23 + v_risk_report.metric24 + v_risk_report.metric25 + v_risk_report.metric26 + v_risk_report.metric27 + v_risk_report.metric28 + v_risk_report.metric29 + v_risk_report.metric30 + v_risk_report.metric31 + v_risk_report.metric32 + v_risk_report.metric33 + v_risk_report.metric34 + v_risk_report.metric35 + v_risk_report.metric36 + v_risk_report.metric37 + v_risk_report.metric38 + v_risk_report.metric39 + v_risk_report.metric40 + v_risk_report.metric41 + v_risk_report.metric42 + v_risk_report.metric43 + v_risk_report.metric44 + v_risk_report.metric45 + v_risk_report.metric46 + v_risk_report.metric47 + v_risk_report.metric48 + v_risk_report.metric49 + v_risk_report.metric50 + v_risk_report.metric51 + v_risk_report.metric52 + v_risk_report.metric53 + v_risk_report.metric54 + v_risk_report.metric55 + v_risk_report.metric56 + v_risk_report.metric57 + v_risk_report.metric58 + v_risk_report.metric59 + v_risk_report.metric60 + v_risk_report.metric61 + v_risk_report.metric62 + v_risk_report.metric63 + v_risk_report.metric64 + v_risk_report.metric65 + v_risk_report.metric66 + v_risk_report.metric67 + v_risk_report.metric68 + v_risk_report.metric69 + v_risk_report.metric70 + v_risk_report.metric71 + v_risk_report.metric72 + v_risk_report.metric73 + v_risk_report.metric74 + v_risk_report.metric75 + v_risk_report.metric76 + v_risk_report.metric77 + v_risk_report.metric78 + v_risk_report.metric79 + v_risk_report.metric80 + v_risk_report.metric81 + v_risk_report.metric82 + v_risk_report.metric83 + v_risk_report.metric84 + v_risk_report.metric85 + v_risk_report.metric86 + v_risk_report.metric87 + v_risk_report.metric88 + v_risk_report.metric89 + v_risk_report.metric90 + v_risk_report.metric91 + v_risk_report.metric92 + v_risk_report.metric93 + v_risk_report.metric94 + v_risk_report.metric95 in

  let v_clearing_record =
    { Clearing_record.f0 = 1; f1 = 1; f2 = 1; f3 = 1; f4 = 1; f5 = 1; f6 = 1; f7 = 1;
        f8 = 1; f9 = 1; f10 = 1; f11 = 1; f12 = 1; f13 = 1; f14 = 1; f15 = 1; f16 = 1;
        f17 = 1; f18 = 1; f19 = 1; f20 = 1; f21 = 1; f22 = 1; f23 = 1; f24 = 1; f25 = 1;
        f26 = 1; f27 = 1; f28 = 1; f29 = 1; f30 = 1; f31 = 1; f32 = 1; f33 = 1; f34 = 1;
        f35 = 1; f36 = 1; f37 = 1; f38 = 1; f39 = 1; f40 = 1; f41 = 1; f42 = 1; f43 = 1;
        f44 = 1; f45 = 1; f46 = 1; f47 = 1; f48 = 1; f49 = 1; f50 = 1; f51 = 1; f52 = 1;
        f53 = 1; f54 = 1; f55 = 1; f56 = 1; f57 = 1; f58 = 1; f59 = 1; f60 = 1; f61 = 1;
        f62 = 1; f63 = 1; f64 = 1; f65 = 1; f66 = 1; f67 = 1; f68 = 1; f69 = 1; f70 = 1;
        f71 = 1; f72 = 1; f73 = 1; f74 = 1; f75 = 1; f76 = 1; f77 = 1; f78 = 1; f79 = 1;
        f80 = 1; f81 = 1; f82 = 1; f83 = 1; f84 = 1; f85 = 1; f86 = 1; f87 = 1; f88 = 1;
        f89 = 1; f90 = 1; f91 = 1; f92 = 1; f93 = 1; f94 = 1; f95 = 1; f96 = 1; f97 = 1;
        f98 = 1; f99 = 1; f100 = 1; f101 = 1; f102 = 1; f103 = 1; f104 = 1; f105 = 1;
        f106 = 1; f107 = 1; f108 = 1; f109 = 1; f110 = 1; f111 = 1; f112 = 1; f113 = 1;
        f114 = 1; f115 = 1; f116 = 1; f117 = 1; f118 = 1; f119 = 1; f120 = 1; f121 = 1;
        f122 = 1; f123 = 1; f124 = 1; f125 = 1; f126 = 1; f127 = 1; f128 = 1; f129 = 1;
        f130 = 1; f131 = 1; f132 = 1; f133 = 1; f134 = 1; f135 = 1; f136 = 1; f137 = 1;
        f138 = 1; f139 = 1; f140 = 1; f141 = 1; f142 = 1; f143 = 1; f144 = 1; f145 = 1;
        f146 = 1; f147 = 1; f148 = 1; f149 = 1; f150 = 1; f151 = 1; f152 = 1; f153 = 1;
        f154 = 1; f155 = 1; f156 = 1; f157 = 1; f158 = 1; f159 = 1; f160 = 1; f161 = 1;
        f162 = 1; f163 = 1; f164 = 1; f165 = 1; f166 = 1; f167 = 1; f168 = 1; f169 = 1;
        f170 = 1; f171 = 1; f172 = 1; f173 = 1; f174 = 1; f175 = 1; f176 = 1; f177 = 1;
        f178 = 1; f179 = 1; f180 = 1; f181 = 1; f182 = 1; f183 = 1; f184 = 1; f185 = 1;
        f186 = 1; f187 = 1; f188 = 1; f189 = 1; f190 = 1; f191 = 1;
    }
  in
  let sum_clearing_record = v_clearing_record.Clearing_record.f0 + v_clearing_record.f1 + v_clearing_record.f2 + v_clearing_record.f3 + v_clearing_record.f4 + v_clearing_record.f5 + v_clearing_record.f6 + v_clearing_record.f7 + v_clearing_record.f8 + v_clearing_record.f9 + v_clearing_record.f10 + v_clearing_record.f11 + v_clearing_record.f12 + v_clearing_record.f13 + v_clearing_record.f14 + v_clearing_record.f15 + v_clearing_record.f16 + v_clearing_record.f17 + v_clearing_record.f18 + v_clearing_record.f19 + v_clearing_record.f20 + v_clearing_record.f21 + v_clearing_record.f22 + v_clearing_record.f23 + v_clearing_record.f24 + v_clearing_record.f25 + v_clearing_record.f26 + v_clearing_record.f27 + v_clearing_record.f28 + v_clearing_record.f29 + v_clearing_record.f30 + v_clearing_record.f31 + v_clearing_record.f32 + v_clearing_record.f33 + v_clearing_record.f34 + v_clearing_record.f35 + v_clearing_record.f36 + v_clearing_record.f37 + v_clearing_record.f38 + v_clearing_record.f39 + v_clearing_record.f40 + v_clearing_record.f41 + v_clearing_record.f42 + v_clearing_record.f43 + v_clearing_record.f44 + v_clearing_record.f45 + v_clearing_record.f46 + v_clearing_record.f47 + v_clearing_record.f48 + v_clearing_record.f49 + v_clearing_record.f50 + v_clearing_record.f51 + v_clearing_record.f52 + v_clearing_record.f53 + v_clearing_record.f54 + v_clearing_record.f55 + v_clearing_record.f56 + v_clearing_record.f57 + v_clearing_record.f58 + v_clearing_record.f59 + v_clearing_record.f60 + v_clearing_record.f61 + v_clearing_record.f62 + v_clearing_record.f63 + v_clearing_record.f64 + v_clearing_record.f65 + v_clearing_record.f66 + v_clearing_record.f67 + v_clearing_record.f68 + v_clearing_record.f69 + v_clearing_record.f70 + v_clearing_record.f71 + v_clearing_record.f72 + v_clearing_record.f73 + v_clearing_record.f74 + v_clearing_record.f75 + v_clearing_record.f76 + v_clearing_record.f77 + v_clearing_record.f78 + v_clearing_record.f79 + v_clearing_record.f80 + v_clearing_record.f81 + v_clearing_record.f82 + v_clearing_record.f83 + v_clearing_record.f84 + v_clearing_record.f85 + v_clearing_record.f86 + v_clearing_record.f87 + v_clearing_record.f88 + v_clearing_record.f89 + v_clearing_record.f90 + v_clearing_record.f91 + v_clearing_record.f92 + v_clearing_record.f93 + v_clearing_record.f94 + v_clearing_record.f95 + v_clearing_record.f96 + v_clearing_record.f97 + v_clearing_record.f98 + v_clearing_record.f99 + v_clearing_record.f100 + v_clearing_record.f101 + v_clearing_record.f102 + v_clearing_record.f103 + v_clearing_record.f104 + v_clearing_record.f105 + v_clearing_record.f106 + v_clearing_record.f107 + v_clearing_record.f108 + v_clearing_record.f109 + v_clearing_record.f110 + v_clearing_record.f111 + v_clearing_record.f112 + v_clearing_record.f113 + v_clearing_record.f114 + v_clearing_record.f115 + v_clearing_record.f116 + v_clearing_record.f117 + v_clearing_record.f118 + v_clearing_record.f119 + v_clearing_record.f120 + v_clearing_record.f121 + v_clearing_record.f122 + v_clearing_record.f123 + v_clearing_record.f124 + v_clearing_record.f125 + v_clearing_record.f126 + v_clearing_record.f127 + v_clearing_record.f128 + v_clearing_record.f129 + v_clearing_record.f130 + v_clearing_record.f131 + v_clearing_record.f132 + v_clearing_record.f133 + v_clearing_record.f134 + v_clearing_record.f135 + v_clearing_record.f136 + v_clearing_record.f137 + v_clearing_record.f138 + v_clearing_record.f139 + v_clearing_record.f140 + v_clearing_record.f141 + v_clearing_record.f142 + v_clearing_record.f143 + v_clearing_record.f144 + v_clearing_record.f145 + v_clearing_record.f146 + v_clearing_record.f147 + v_clearing_record.f148 + v_clearing_record.f149 + v_clearing_record.f150 + v_clearing_record.f151 + v_clearing_record.f152 + v_clearing_record.f153 + v_clearing_record.f154 + v_clearing_record.f155 + v_clearing_record.f156 + v_clearing_record.f157 + v_clearing_record.f158 + v_clearing_record.f159 + v_clearing_record.f160 + v_clearing_record.f161 + v_clearing_record.f162 + v_clearing_record.f163 + v_clearing_record.f164 + v_clearing_record.f165 + v_clearing_record.f166 + v_clearing_record.f167 + v_clearing_record.f168 + v_clearing_record.f169 + v_clearing_record.f170 + v_clearing_record.f171 + v_clearing_record.f172 + v_clearing_record.f173 + v_clearing_record.f174 + v_clearing_record.f175 + v_clearing_record.f176 + v_clearing_record.f177 + v_clearing_record.f178 + v_clearing_record.f179 + v_clearing_record.f180 + v_clearing_record.f181 + v_clearing_record.f182 + v_clearing_record.f183 + v_clearing_record.f184 + v_clearing_record.f185 + v_clearing_record.f186 + v_clearing_record.f187 + v_clearing_record.f188 + v_clearing_record.f189 + v_clearing_record.f190 + v_clearing_record.f191 in

  let t1 = { Shapes.x = 1.; y = 2.; z = 3. } in
  let t2 = { Shapes.Quat.qx = 1.; qy = 2.; qz = 3.; qw = 4. } in
  let u1 = { Exchange.Currency.iso_code = 1 } in
  let u2 = { Exchange.Leg.price = 1.; qty = 2. } in
  let u3 = { Exchange.Counterparty.id = 1; credit_rating = 2; exposure_limit = 3 } in
  a.Tick.price_step + b.Symbol.code + c.Quote.bid + c.ask
  + int_of_float (d.Spread.bid +. d.ask)
  + e.Ticker.last_price + e.tick_size
  + f.Trade.price + f.qty + f.side
  + int_of_float (g.Greeks.delta +. g.gamma +. g.theta)
  + h.Level.price + h.qty + h.orders
  + j.Ohlc.o + j.h + j.l + j.c
  + kk.Book_top.bid_px + kk.bid_qty + kk.ask_px + kk.ask_qty
  + l.Fill.price + l.qty + l.fee + l.venue + l.ts
  + m.Order.id + int_of_float (m.price +. m.stop +. m.limit_px) + m.qty + m.side
  + o.Portfolio.equities + o.bonds + o.options + o.futures + o.cash + o.margin
  + p.Instrument.symbol_id + p.exchange_id + p.tick_size + p.lot_size
  + p.expiry + p.strike + p.multiplier + p.sector
  + sum_settlement + sum_market_data + sum_audit_trail
  + sum_statement + sum_risk_report + sum_clearing_record
  + int_of_float (t1.Shapes.x +. t1.y +. t1.z)
  + int_of_float (t2.Shapes.Quat.qx +. t2.qy +. t2.qz +. t2.qw)
  + u1.Exchange.Currency.iso_code
  + int_of_float (u2.Exchange.Leg.price +. u2.qty)
  + u3.Exchange.Counterparty.id + u3.credit_rating + u3.exposure_limit
;;

(* Records beside everything the counter deliberately does not claim:
   the tokens are attributed; the array and the float boxing are the
   books' unattributed gap - visible, meaningful, and honest. *)
let%profile the_gap n =
  sink := [];
  let arr = Array.init n (fun i -> { id = i; weight = i }) in
  let noise = Array.init n float_of_int in
  keep arr;
  keep noise;
  Array.length arr + Array.length noise
;;

(* Reads every field once (and mutates the mutable one) so the demo
   compiles without warning waivers. *)
let checksum () =
  let t = { id = 1; weight = 2 } in
  let c = { hits = 0; step = 1 } in
  c.hits <- c.hits + 1;
  let (H { fd }) = H { fd = 3 } in
  let (A { seq; len }) = A { seq = 4; len = 5 } in
  let v = Shapes.vec_of 1 in
  t.id + t.weight + c.hits + c.step + fd + seq + len
  + { value = 6 }.value
  + { tag = 7 }.tag
  + { ox = 8; oy = 9 }.ox
  + { ox = 8; oy = 9 }.oy
  + { Red.v = 10 }.Red.v
  + int_of_float
      ({ Blue.v = 1.; w = 2. }.Blue.v
       +. { Blue.v = 1.; w = 2. }.Blue.w
       +. v.Shapes.x
       +. v.y
       +. v.z)
  + { inner = t; extra = 11 }.inner.id
  + { inner = t; extra = 11 }.extra
  + { payload = 12 }.payload
;;

let () =
  Random.self_init () (* only [assortment]'s per-type multipliers use this *);
  Printf.printf "mixture            -> %d\n" (mixture 10_000);
  Printf.printf "cross_module       -> %d\n" (cross_module 10_000);
  Printf.printf "same_name_twins    -> %d\n" (same_name_twins 10_000);
  Printf.printf "inline_packets     -> %d\n" (inline_packets 10_000);
  Printf.printf "zero_cost          -> %d\n" (zero_cost 10_000);
  Printf.printf "static_vs_mutable  -> %d\n" (static_vs_mutable 10_000);
  Printf.printf "with_update_copies -> %d\n" (with_update_copies 10_000);
  Printf.printf "nested             -> %d\n" (nested 10_000);
  Printf.printf "boxes              -> %d\n" (boxes 10_000);
  Printf.printf "the_gap            -> %d\n" (the_gap 100_000);
  (* not a round base either - see assortment's own per-type multiplier
     for why the count needn't look machine-picked *)
  Printf.printf "assortment         -> %d\n" (assortment (4_000 + Random.int 8_000));
  Printf.printf "checksum           -> %d\n" (checksum ());
  Printf.printf "assortment_checksum -> %d\n" (assortment_checksum ())
;;
