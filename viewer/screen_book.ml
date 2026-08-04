open Core
open Virtual_dom
module Book_id = Trace_data.Book_id

(* Screen 03 — The Open Book: the regression behind one spine. Raw samples
   as a scatter, the fitted line through the origin, and the numbers in a
   card. Chart plate is 620x350 with the origin at (70, 300). *)

let origin_x = 70.
let origin_y = 300.
let plot_top = 16.
let axis_right = 585.
let x_span = 412.
let y_span = origin_y -. 20.

(* Ticks that cover the data: 1/2/5 steps extended to the first multiple at
   or above the max, so the top gridline clears the highest sample. *)
let covering_ticks ~max_value ~target =
  match Hum.nice_ticks ~max_value ~target with
  | [] -> []
  | ticks ->
    let step = List.hd_exn ticks in
    let k = Int.max 1 (Float.to_int (Float.round_up (max_value /. step))) in
    List.init k ~f:(fun i -> step *. Float.of_int (i + 1))
;;

let r_squared ~slope points =
  let ys = List.map points ~f:snd in
  let n = Float.of_int (List.length ys) in
  if List.is_empty ys
  then 1.
  else (
    let mean = List.sum (module Float) ys ~f:Fn.id /. n in
    let ss_tot = List.sum (module Float) ys ~f:(fun y -> (y -. mean) **. 2.) in
    let ss_res =
      List.sum (module Float) points ~f:(fun (x, y) -> (y -. (slope *. x)) **. 2.)
    in
    if Float.(ss_tot <= 0.) then 1. else 1. -. (ss_res /. ss_tot))
;;

let chart ~metric ~slope ~points =
  let max_x =
    List.map points ~f:fst |> List.max_elt ~compare:Float.compare |> Option.value ~default:1.
  in
  let max_y =
    List.map points ~f:snd |> List.max_elt ~compare:Float.compare |> Option.value ~default:1.
  in
  let x_ticks = covering_ticks ~max_value:max_x ~target:4 in
  let y_ticks = covering_ticks ~max_value:max_y ~target:4 in
  let x_top = Option.value (List.last x_ticks) ~default:1. in
  let y_top = Option.value (List.last y_ticks) ~default:1. in
  let x_px v = origin_x +. (v /. x_top *. x_span) in
  let y_px v = origin_y -. (v /. y_top *. y_span) in
  let y_unit_scale, y_unit =
    if String.equal metric "nanos" then Hum.time_unit_for y_top else 1., ""
  in
  let y_tick_label v =
    let scaled = v /. y_unit_scale in
    let num =
      if Float.(scaled >= 1000.)
      then Hum.grouped_int scaled
      else sprintf "%g" (Float.round_decimal scaled ~decimal_digits:2)
    in
    if String.is_empty y_unit then num else num ^ " " ^ y_unit
  in
  let gridlines =
    Svg.path
      ~attrs:
        [ Svg.stroke Svg.ink; Svg.stroke_opacity 0.12; Svg.stroke_width 1.; Svg.fill Svg.none ]
      (Svg.strokes_d
         (List.map y_ticks ~f:(fun v -> (origin_x, y_px v), (axis_right -. 5., y_px v))))
  in
  let axes =
    [ Svg.path
        ~attrs:
          [ Svg.stroke Svg.ink; Svg.stroke_opacity 0.7; Svg.stroke_width 1.2; Svg.fill Svg.none ]
        (sprintf "M%g %gV%gH%g" origin_x plot_top origin_y axis_right)
    ; Svg.path
        ~attrs:
          [ Svg.stroke Svg.ink; Svg.stroke_opacity 0.7; Svg.stroke_width 1.2; Svg.fill Svg.none ]
        (Svg.strokes_d
           (List.map x_ticks ~f:(fun v -> (x_px v, origin_y), (x_px v, origin_y +. 6.))
            @ List.map y_ticks ~f:(fun v -> (origin_x, y_px v), (origin_x -. 6., y_px v))))
    ]
  in
  let tick_labels =
    Svg.g
      ~attrs:[ Svg.stroke Svg.none; Svg.fill "var(--color-neutral-700)"; Svg.font_size 12. ]
      (List.map x_ticks ~f:(fun v ->
         Svg.text
           ~attrs:
             [ Svg.x (x_px v); Svg.y (origin_y +. 22.); Svg.attr "text-anchor" "middle" ]
           (sprintf "%g" v))
       @ List.map y_ticks ~f:(fun v ->
         Svg.text
           ~attrs:
             [ Svg.x (origin_x -. 12.); Svg.y (y_px v +. 4.); Svg.attr "text-anchor" "end" ]
           (y_tick_label v))
       @ [ Svg.text
             ~attrs:
               [ Svg.x ((origin_x +. axis_right) /. 2.)
               ; Svg.y 344.
               ; Svg.attr "text-anchor" "middle"
               ; Svg.font_size 14.
               ]
             "runs per batch"
         ; Svg.text
             ~attrs:
               [ Svg.attr
                   "transform"
                   (sprintf "translate(18,%g) rotate(-90)" ((plot_top +. origin_y) /. 2.))
               ; Svg.attr "text-anchor" "middle"
               ; Svg.font_size 14.
               ]
             (Hum.metric_name ~metric y_top ^ " per batch")
         ])
  in
  let fit_line, label_anchor =
    if Float.(slope <= 0.)
    then [], (0., 0.)
    else (
      let x_end_val =
        Float.min x_top ((y_top *. (y_span /. (origin_y -. plot_top))) /. slope *. 1.06)
      in
      let x_end_val = Float.min x_end_val (x_top *. 1.0) in
      let ex = x_px x_end_val
      and ey = Float.max plot_top (y_px (slope *. x_end_val)) in
      ( [ Svg.path
            ~attrs:[ Svg.stroke "var(--color-accent)"; Svg.stroke_width 2.; Svg.fill Svg.none ]
            (sprintf "M%g %gL%g %g" origin_x origin_y ex ey)
        ]
      , (ex, ey) ))
  in
  let slope_label =
    match fit_line with
    | [] -> []
    | _ ->
      (* Sit the label above the line at ~62% of its run, kept inside the
         plot so it never clips at the frame. *)
      let ex, ey = label_anchor in
      let lx = Float.min (origin_x +. ((ex -. origin_x) *. 0.62)) 430. in
      let ly = Float.max 30. (origin_y +. ((ey -. origin_y) *. 0.62) -. 16.) in
      [ Svg.text
          ~attrs:
            [ Svg.x lx
            ; Svg.y ly
            ; Svg.font_size 14.
            ; Svg.fill "var(--color-accent-800)"
            ; Svg.attr "font-style" "italic"
            ]
          (sprintf "y = %.1f · x" slope)
      ]
  in
  let dots =
    Svg.g
      ~attrs:[ Svg.fill Svg.ink ]
      (List.map points ~f:(fun (px, py) ->
         Svg.node
           "circle"
           ~attrs:[ Svg.fattr "cx" (x_px px); Svg.fattr "cy" (y_px py); Svg.fattr "r" 4.5 ]
           [ Svg.node
               "title"
               ~attrs:[]
               [ Vdom.Node.text
                   (sprintf "runs %g — %s" px (Hum.metric_value ~metric py))
               ]
           ]))
  in
  Svg.node
    "svg"
    ~attrs:
      [ Svg.viewbox ~min_x:0. ~min_y:0. ~w:620. ~h:350.
      ; Svg.attr "width" "100%"
      ; Svg.attr "style" "display:block"
      ; Svg.attr "role" "img"
      ; Svg.attr "aria-label" "Scatter of samples with the fitted line through the origin"
      ]
    ((gridlines :: axes) @ [ tick_labels ] @ fit_line @ slope_label @ [ dots ])
;;

let sample_table ~metric ~points =
  let row ?(muted = false) left right =
    Vdom.Node.tr
      [ Vdom.Node.td [ Vdom.Node.text left ]
      ; Vdom.Node.td
          ~attrs:
            [ Vdom.Attr.create
                "style"
                (if muted
                 then "text-align:right;color:var(--color-neutral-600)"
                 else "text-align:right")
            ]
          [ Vdom.Node.text right ]
      ]
  in
  let fmt v = Hum.grouped_int v in
  let rows =
    let n = List.length points in
    if n <= 6
    then List.map points ~f:(fun (x, y) -> row (sprintf "%g" x) (fmt y))
    else (
      let first = List.take points 3 in
      let last = List.last_exn points in
      List.map first ~f:(fun (x, y) -> row (sprintf "%g" x) (fmt y))
      @ [ row
            ~muted:true
            "…"
            (sprintf
               "%g – %g"
               (fst (List.nth_exn points 3))
               (fst (List.nth_exn points (n - 2))))
        ]
      @ [ row (sprintf "%g" (fst last)) (fmt (snd last)) ])
  in
  Vdom.Node.create
    "table"
    ~attrs:[ Vdom.Attr.class_ "table" ]
    [ Vdom.Node.create
        "thead"
        ~attrs:[]
        [ Vdom.Node.tr
            [ Vdom.Node.th [ Vdom.Node.text "Runs" ]
            ; Vdom.Node.th
                ~attrs:[ Vdom.Attr.create "style" "text-align:right" ]
                [ Vdom.Node.text (metric ^ " / batch") ]
            ]
        ]
    ; Vdom.Node.create "tbody" ~attrs:[] rows
    ]
;;

let slope_line ~metric slope =
  if String.equal metric "nanos"
  then sprintf "slope %.1f ns / run" slope
  else if Hum.is_words metric
  then sprintf "slope %.1f w / run" slope
  else sprintf "slope %.2f / run" slope
;;

(* The size histogram, as bars in the heap the open book belongs to: a
   minor_* book gets the minor distribution, a major_* book the major one.
   Where [minor_words] is one number - everything added up - this is the
   shape behind it, which is what separates "many small blocks" from "one
   enormous one" at identical totals.

   Bars are plain divs scaled against the largest bucket, not SVG: the
   chart above needs real coordinates, a bar list does not. Counts are
   totals across the run's samples, not per call, so they are labelled
   as blocks rather than given a per-call unit. *)
let size_histogram ~(heap : string) (buckets : Trace_data.Size_bucket.t list) =
  let biggest =
    List.map buckets ~f:(fun (b : Trace_data.Size_bucket.t) -> b.count)
    |> List.max_elt ~compare:Int.compare
    |> Option.value ~default:1
  in
  let row (b : Trace_data.Size_bucket.t) =
    let pct = Float.of_int b.count /. Float.of_int (Int.max 1 biggest) *. 100. in
    Vdom.Node.div
      ~attrs:
        [ Vdom.Attr.create
            "style"
            "display:grid;grid-template-columns:104px 1fr 34px;align-items:center;gap:8px;margin-bottom:3px"
        ]
      [ Vdom.Node.div
          ~attrs:
            [ Vdom.Attr.create
                "style"
                "font-size:12px;color:var(--color-neutral-700);text-align:right"
            ]
          [ Vdom.Node.text b.bucket ]
      ; Vdom.Node.div
          ~attrs:
            [ Vdom.Attr.create
                "style"
                "background:var(--color-neutral-200);border-radius:2px;height:12px"
            ]
          [ Vdom.Node.div
              ~attrs:
                [ Vdom.Attr.create
                    "style"
                    (sprintf
                       "width:%.1f%%;height:12px;border-radius:2px;background:var(--color-accent,#8a6d3b)"
                       (Float.max pct 2.))
                ]
              []
          ]
      ; Vdom.Node.div
          ~attrs:[ Vdom.Attr.create "style" "font-size:12px;text-align:right" ]
          [ Vdom.Node.text (Int.to_string b.count) ]
      ]
  in
  Vdom.Node.div
    [ Vdom.Node.div
        ~attrs:
          [ Vdom.Attr.create
              "style"
              "margin-top:14px;margin-bottom:6px;font-size:13px;color:var(--color-neutral-700)"
          ]
        [ Vdom.Node.text (sprintf "%s allocations by size (blocks, whole run)" heap) ]
    ; Vdom.Node.div (List.map buckets ~f:row)
    ]
;;

(* What the measured window's record constructions were made of, by
   type - the answer no size- or backtrace-based view can give, since
   both outlive the types they came from. Shown on the allocation books
   (minor/major words and allocs), whose window and header-free word
   basis it shares.

   One caution, reflected in the caption: the counter is heap-blind and
   window-wide - one table for the whole window, not one per heap - so
   its rows compare against the minor and major books TOGETHER, and
   even that total can come up short of the rows: the optimizer
   stack-allocates records that never escape, which the source-level
   count sees and no heap book ever will. Rows exceeding the open book
   mean exactly that, not a counting bug.

   The percentage is of the shelf's attributed words - a row the export
   could not resolve (a bare site in angle brackets) has no size, prints
   an em dash, and is excluded from the total it would distort. *)
let types_table (types : Trace_data.Type_row.t list) =
  let attributed =
    List.sum
      (module Int)
      types
      ~f:(fun (r : Trace_data.Type_row.t) -> Option.value r.words ~default:0)
  in
  let rows =
    List.map types ~f:(fun (r : Trace_data.Type_row.t) ->
      let words, share =
        match r.words with
        | None -> "—", "—"
        | Some words ->
          ( Hum.grouped_int (Float.of_int words) ^ " w"
          , sprintf "%.1f%%" (100. *. Float.of_int words /. Float.of_int (Int.max 1 attributed)) )
      in
      Vdom.Node.tr
        [ Vdom.Node.td [ Vdom.Node.text r.type_name ]
        ; Vdom.Node.td
            ~attrs:
              [ Vdom.Attr.create "style" "text-align:right;color:var(--color-neutral-600)" ]
            [ Vdom.Node.text (Hum.grouped_int (Float.of_int r.allocs)) ]
        ; Vdom.Node.td
            ~attrs:[ Vdom.Attr.create "style" "text-align:right" ]
            [ Vdom.Node.text words ]
        ; Vdom.Node.td
            ~attrs:
              [ Vdom.Attr.create "style" "text-align:right;color:var(--color-neutral-600)" ]
            [ Vdom.Node.text share ]
        ])
  in
  let right_th label =
    Vdom.Node.th
      ~attrs:[ Vdom.Attr.create "style" "text-align:right" ]
      [ Vdom.Node.text label ]
  in
  Vdom.Node.div
    [ Vdom.Node.div
        ~attrs:
          [ Vdom.Attr.create
              "style"
              "margin-top:14px;margin-bottom:6px;font-size:13px;color:var(--color-neutral-700)"
          ]
        [ Vdom.Node.text
            "Record constructions by type (whole window, both heaps; stack \
             allocation can put rows above the books)"
        ]
    ; Vdom.Node.create
        "table"
        ~attrs:[ Vdom.Attr.class_ "table" ]
        [ Vdom.Node.create
            "thead"
            ~attrs:[]
            [ Vdom.Node.tr
                [ Vdom.Node.th [ Vdom.Node.text "Type" ]
                ; right_th "Allocs"
                ; right_th "Words"
                ; right_th "Share"
                ]
            ]
        ; Vdom.Node.create "tbody" ~attrs:[] rows
        ]
    ]
;;

(* The live_* books say how much a call retains; these say where it was
   retained. Shown only on those books, since that is the question the
   answer belongs to - on a nanos book the same list would be noise.

   The site is the allocating line, which is often not the profiled
   binding's own: walking out of the stdlib lands on whichever frame first
   belongs to this project, so a caller's line can appear here. *)
let leak_table (leaks : Trace_data.Leak.t list) =
  let short site =
    (* the display form is "file:line (Some__Long__Module.fn)"; the module
       path is redundant next to the function name already in the title *)
    match String.lsplit2 site ~on:'(' with
    | Some (position, _) -> String.strip position
    | None -> site
  in
  let rows =
    List.map leaks ~f:(fun (l : Trace_data.Leak.t) ->
      Vdom.Node.tr
        [ Vdom.Node.td [ Vdom.Node.text (short l.site) ]
        ; Vdom.Node.td
            ~attrs:
              [ Vdom.Attr.create "style" "text-align:right;color:var(--color-neutral-600)" ]
            [ Vdom.Node.text (Int.to_string l.allocs) ]
        ; Vdom.Node.td
            ~attrs:[ Vdom.Attr.create "style" "text-align:right" ]
            [ Vdom.Node.text (Hum.grouped_int (Float.of_int l.words) ^ " w") ]
        ])
  in
  Vdom.Node.div
    [ Vdom.Node.div
        ~attrs:
          [ Vdom.Attr.create
              "style"
              "margin-top:14px;margin-bottom:6px;font-size:13px;color:var(--color-neutral-700)"
          ]
        [ Vdom.Node.text "Still outstanding, by allocating line" ]
    ; Vdom.Node.create
        "table"
        ~attrs:[ Vdom.Attr.class_ "table" ]
        [ Vdom.Node.create
            "thead"
            ~attrs:[]
            [ Vdom.Node.tr
                [ Vdom.Node.th [ Vdom.Node.text "Site" ]
                ; Vdom.Node.th
                    ~attrs:[ Vdom.Attr.create "style" "text-align:right" ]
                    [ Vdom.Node.text "Allocs" ]
                ; Vdom.Node.th
                    ~attrs:[ Vdom.Attr.create "style" "text-align:right" ]
                    [ Vdom.Node.text "Words" ]
                ]
            ]
        ; Vdom.Node.create "tbody" ~attrs:[] rows
        ]
    ]
;;

(* The modal. [wall] provides context (the thickness scale); [shelf] is
   the open book's own shelf, passed in rather than looked up by name so
   duplicate function names can't resolve to the wrong one. *)
let view ~(wall : Trace_data.Wall.t) ~(shelf : Trace_data.Shelf.t) ~(id : Book_id.t)
  ~on_close ~on_next =
  (
    let value =
      List.Assoc.find shelf.per_call id.metric ~equal:String.equal
      |> Option.value ~default:0.
    in
    let points =
      List.filter_map shelf.samples ~f:(fun s ->
        Option.map (Trace_data.Sample.value s ~metric:id.metric) ~f:(fun v ->
          Float.of_int s.runs, v))
    in
    let runs = List.map points ~f:fst in
    let min_runs = List.min_elt runs ~compare:Float.compare |> Option.value ~default:0. in
    let max_runs = List.max_elt runs ~compare:Float.compare |> Option.value ~default:0. in
    let r2 = r_squared ~slope:value points in
    let title =
      id.function_name ^ " · " ^ Hum.metric_name ~metric:id.metric value
    in
    let card =
      Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "card" ]
        [ Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "card-kicker" ]
            [ Vdom.Node.text "Current selection" ]
        ; Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "card-title"; Vdom.Attr.create "style" "font-size:24px" ]
            [ Vdom.Node.text id.function_name ]
        ; Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "card-body"; Vdom.Attr.create "style" "font-size:15px;line-height:1.6" ]
            [ Vdom.Node.div [ Vdom.Node.text (sprintf "%s:%d" wall.file shelf.line) ]
            ; Vdom.Node.div
                [ Vdom.Node.text "metric "
                ; Vdom.Node.create
                    "em"
                    ~attrs:[]
                    [ Vdom.Node.text (Hum.metric_name ~metric:id.metric value) ]
                ]
            ; Vdom.Node.div
                [ Vdom.Node.text "per call "
                ; Vdom.Node.strong
                    [ Vdom.Node.text (Hum.metric_value ~metric:id.metric value) ]
                ]
            ; Vdom.Node.div [ Vdom.Node.text (slope_line ~metric:id.metric value) ]
            ; Vdom.Node.div
                [ Vdom.Node.text
                    (sprintf
                       "samples %d · runs %g…%g"
                       (List.length points)
                       min_runs
                       max_runs)
                ]
            ; Vdom.Node.div [ Vdom.Node.text (sprintf "R² %.3f" r2) ]
            ]
        ; Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "card-meta" ]
            [ Vdom.Node.text
                (sprintf
                   "thickness log %.2f of %.2f on this wall"
                   (Float.log10 value)
                   (Trace_data.max_log wall))
            ]
        ]
    in
    Vdom.Node.div
      ~attrs:
        [ Vdom.Attr.class_ "dialog-backdrop"
        ; Vdom.Attr.on_click (fun _ -> on_close)
        ]
      [ Vdom.Node.div
          ~attrs:
            [ Vdom.Attr.class_ "dialog elev-lg babel-dialog"
            ; Vdom.Attr.on_click (fun _ -> Vdom.Effect.Stop_propagation)
            ]
          [ Vdom.Node.div
              ~attrs:[ Vdom.Attr.class_ "babel-dialog-grid" ]
              [ Vdom.Node.div
                  ~attrs:[ Vdom.Attr.class_ "babel-dialog-left" ]
                  [ Vdom.Node.div
                      ~attrs:[ Vdom.Attr.create "style" "display:flex;align-items:baseline;gap:16px;margin-bottom:2px" ]
                      [ Vdom.Node.div
                          ~attrs:
                            [ Vdom.Attr.class_ "dialog-title"
                            ; Vdom.Attr.create "style" "font-size:30px"
                            ]
                          [ Vdom.Node.text title ]
                      ; Vdom.Node.span
                          ~attrs:[ Vdom.Attr.class_ "tag tag-accent" ]
                          [ Vdom.Node.text "book open" ]
                      ]
                  ; Vdom.Node.div
                      ~attrs:
                        [ Vdom.Attr.create
                            "style"
                            "font-size:15px;color:var(--color-neutral-700);margin-bottom:14px"
                        ]
                      [ Vdom.Node.text
                          "Raw samples as a scatter, the fitted line through the origin \
                           — x = runs per batch, y = the metric's total for that batch"
                      ]
                  ; chart ~metric:id.metric ~slope:value ~points
                  ]
              ; Vdom.Node.div
                  ~attrs:[ Vdom.Attr.class_ "babel-dialog-right" ]
                  [ card
                  ; sample_table ~metric:id.metric ~points
                  ; (if String.is_prefix id.metric ~prefix:"live_"
                        && not (List.is_empty shelf.leaks)
                     then leak_table shelf.leaks
                     else Vdom.Node.none)
                  ; (* a minor_*/major_* book shows its own heap's shape *)
                    (match String.lsplit2 id.metric ~on:'_' with
                     | None -> Vdom.Node.none
                     | Some (heap, _) ->
                       (match List.Assoc.find shelf.sizes heap ~equal:String.equal with
                        | None | Some [] -> Vdom.Node.none
                        | Some buckets -> size_histogram ~heap buckets))
                  ; (* ...and what those allocations were made of, where
                       the type table resolved any. Allocation books
                       only - a minor_gcs book counts GC cycles, and a
                       construction table under it would be noise. *)
                    (match String.lsplit2 id.metric ~on:'_' with
                     | Some (("minor" | "major"), ("words" | "allocs"))
                       when not (List.is_empty shelf.types) ->
                       types_table shelf.types
                     | Some _ | None -> Vdom.Node.none)
                  ; Vdom.Node.div
                      ~attrs:[ Vdom.Attr.class_ "dialog-actions" ]
                      [ Vdom.Node.button
                          ~attrs:
                            [ Vdom.Attr.class_ "btn btn-secondary"
                            ; Vdom.Attr.on_click (fun _ -> on_next)
                            ]
                          [ Vdom.Node.text "Next book" ]
                      ; Vdom.Node.button
                          ~attrs:
                            [ Vdom.Attr.class_ "btn btn-ghost"
                            ; Vdom.Attr.on_click (fun _ -> on_close)
                            ]
                          [ Vdom.Node.text "Close" ]
                      ]
                  ]
              ]
          ]
      ])
;;
