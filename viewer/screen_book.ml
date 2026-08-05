open Core
open Virtual_dom
module Book_id = Trace_data.Book_id

(* Screen 03 — The Open Book: the regression behind one spine. Raw samples as
   a scatter, the fitted line through the origin, and the numbers in a card.
   Chart plate is 620x350 with the origin at (70, 300). *)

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

let points_of_samples samples ~metric =
  List.filter_map samples ~f:(fun (s : Trace_data.Sample.t) ->
    Option.map (Trace_data.Sample.value s ~metric) ~f:(fun v ->
      Float.of_int s.runs, v))
;;

(* R² over (actual, predicted) pairs: 1 − RSS/SStot. [None] when the response
   has no variance (SStot ≤ 0) — a constant column leaves nothing to explain,
   and the honest label for that is "R² —", never 1.000. *)
let r_squared pairs =
  let n = Float.of_int (List.length pairs) in
  if List.is_empty pairs
  then None
  else (
    let mean = List.sum (module Float) pairs ~f:fst /. n in
    let ss_tot =
      List.sum (module Float) pairs ~f:(fun (y, _) -> (y -. mean) **. 2.)
    in
    let ss_res =
      List.sum (module Float) pairs ~f:(fun (y, predicted) ->
        (y -. predicted) **. 2.)
    in
    if Float.(ss_tot <= 0.) then None else Some (1. -. (ss_res /. ss_tot)))
;;

let r_squared_string = function Some r2 -> sprintf "%.3f" r2 | None -> "—"

(* A model's nuisance terms: every predictor past the [one + runs] every
   selected model carries. Their presence is what switches the chart from
   "the fit is this line" to "the fit is these ghost predictions". *)
let nuisance_terms (fit : Trace_data.Fit.t) =
  List.filter (Trace_data.Fit.terms fit) ~f:(fun (predictor, _) ->
    (not (String.equal predictor "one"))
    && not (String.equal predictor "runs"))
;;

let chart
  ~metric
  ~slope
  ~model
  ~ghost_points
  ~points
  ~baseline_slope
  ~baseline_points
  =
  (* One scale covers both runs, so the two scatters are comparable by eye —
     the whole point of drawing them on the same plate. *)
  let all_points = points @ baseline_points in
  let max_x =
    List.map all_points ~f:fst
    |> List.max_elt ~compare:Float.compare
    |> Option.value ~default:1.
  in
  let max_y =
    List.map all_points ~f:snd
    |> List.max_elt ~compare:Float.compare
    |> Option.value ~default:1.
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
        [ Svg.stroke Svg.ink
        ; Svg.stroke_opacity 0.12
        ; Svg.stroke_width 1.
        ; Svg.fill Svg.none
        ]
      (Svg.strokes_d
         (List.map y_ticks ~f:(fun v ->
            (origin_x, y_px v), (axis_right -. 5., y_px v))))
  in
  let axes =
    [ Svg.path
        ~attrs:
          [ Svg.stroke Svg.ink
          ; Svg.stroke_opacity 0.7
          ; Svg.stroke_width 1.2
          ; Svg.fill Svg.none
          ]
        (sprintf "M%g %gV%gH%g" origin_x plot_top origin_y axis_right)
    ; Svg.path
        ~attrs:
          [ Svg.stroke Svg.ink
          ; Svg.stroke_opacity 0.7
          ; Svg.stroke_width 1.2
          ; Svg.fill Svg.none
          ]
        (Svg.strokes_d
           (List.map x_ticks ~f:(fun v ->
              (x_px v, origin_y), (x_px v, origin_y +. 6.))
            @ List.map y_ticks ~f:(fun v ->
              (origin_x, y_px v), (origin_x -. 6., y_px v))))
    ]
  in
  let tick_labels =
    Svg.g
      ~attrs:
        [ Svg.stroke Svg.none
        ; Svg.fill "var(--color-neutral-700)"
        ; Svg.font_size 12.
        ]
      (List.map x_ticks ~f:(fun v ->
         Svg.text
           ~attrs:
             [ Svg.x (x_px v)
             ; Svg.y (origin_y +. 22.)
             ; Svg.attr "text-anchor" "middle"
             ]
           (sprintf "%g" v))
       @ List.map y_ticks ~f:(fun v ->
         Svg.text
           ~attrs:
             [ Svg.x (origin_x -. 12.)
             ; Svg.y (y_px v +. 4.)
             ; Svg.attr "text-anchor" "end"
             ]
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
                   (sprintf
                      "translate(18,%g) rotate(-90)"
                      ((plot_top +. origin_y) /. 2.))
               ; Svg.attr "text-anchor" "middle"
               ; Svg.font_size 14.
               ]
             (Hum.metric_name ~metric y_top ^ " per batch")
         ])
  in
  (* Where a fit line leaves the plate: clipped to the top gridline or the
     right edge, whichever the slope reaches first. *)
  let fit_line_end slope =
    let x_end_val =
      Float.min
        x_top
        (y_top *. (y_span /. (origin_y -. plot_top)) /. slope *. 1.06)
    in
    let x_end_val = Float.min x_end_val (x_top *. 1.0) in
    x_px x_end_val, Float.max plot_top (y_px (slope *. x_end_val))
  in
  (* The plate's data-space ceiling: the y value whose pixel row is the top
     of the plot area. *)
  let y_ceiling = y_top *. ((origin_y -. plot_top) /. y_span) in
  (* An affine fit y = a + b·x clipped to the plate: the sub-segment of x ∈
     [0, x_top] where y stays within [0, y_ceiling], or [None] when the line
     never enters the plate. *)
  let affine_segment ~intercept ~slope =
    let y_at x = intercept +. (slope *. x) in
    if Float.(Float.abs slope <= 1e-12)
    then
      if Float.(intercept >= 0.) && Float.(intercept <= y_ceiling)
      then Some ((0., intercept), (x_top, intercept))
      else None
    else (
      let x_at y = (y -. intercept) /. slope in
      let x_low = x_at 0. in
      let x_high = x_at y_ceiling in
      let x_start = Float.max 0. (Float.min x_low x_high) in
      let x_end = Float.min x_top (Float.max x_low x_high) in
      if Float.(x_start <= x_end)
      then Some ((x_start, y_at x_start), (x_end, y_at x_end))
      else None)
  in
  (* The coefficient speaks the axis's unit, matching the ticks. *)
  let coefficient_str coeff =
    let scaled = coeff /. y_unit_scale in
    let num =
      if Float.(Float.abs scaled >= 1000.)
      then Hum.grouped_int scaled
      else if Float.(Float.abs scaled >= 0.01) || Float.(scaled = 0.)
      then sprintf "%g" (Float.round_decimal scaled ~decimal_digits:2)
      else
        (* a coefficient tiny in the axis's unit must not print "0" *)
        sprintf "%.2g" scaled
    in
    if String.is_empty y_unit then num else num ^ " " ^ y_unit
  in
  let equation slope = sprintf "y = %s · x" (coefficient_str slope) in
  (* [None] means no selected model rides with this shelf (an old trace): the
     through-origin line from the per_call slope, exactly as before. *)
  let model_intercept =
    Option.map model ~f:(fun fit ->
      Option.value
        (Trace_data.Fit.coefficient fit ~predictor:"one")
        ~default:0.)
  in
  let has_nuisance =
    match model with
    | None -> false
    | Some fit -> not (List.is_empty (nuisance_terms fit))
  in
  let baseline_fit =
    match baseline_slope with
    | Some slope when Float.(slope > 0.) ->
      let ex, ey = fit_line_end slope in
      (* Dashed as well as muted: the two runs stay tellable apart in print
         and for color-blind readers. *)
      [ Svg.path
          ~attrs:
            [ Svg.stroke "var(--color-neutral-500)"
            ; Svg.stroke_width 1.8
            ; Svg.attr "stroke-dasharray" "7 5"
            ; Svg.fill Svg.none
            ]
          (sprintf "M%g %gL%g %g" origin_x origin_y ex ey)
      ]
    | Some _ | None -> []
  in
  let fit_line =
    match model_intercept with
    | None ->
      if Float.(slope <= 0.)
      then []
      else (
        let ex, ey = fit_line_end slope in
        [ Svg.path
            ~attrs:
              [ Svg.stroke "var(--color-accent)"
              ; Svg.stroke_width 2.
              ; Svg.fill Svg.none
              ]
            (sprintf "M%g %gL%g %g" origin_x origin_y ex ey)
        ])
    | Some intercept ->
      (match affine_segment ~intercept ~slope with
       | None -> []
       | Some ((x1, y1), (x2, y2)) ->
         [ Svg.path
             ~attrs:
               [ Svg.stroke "var(--color-accent)"
               ; Svg.stroke_width 2.
               ; Svg.fill Svg.none
               ]
             (sprintf "M%g %gL%g %g" (x_px x1) (y_px y1) (x_px x2) (y_px y2))
         ])
  in
  (* A nuisance model's chart equation ends "+ …": the plotted line only
     carries the one/runs terms, and the card spells out the rest. *)
  let fit_equation =
    (* Same |a| >= 0.005 cutoff as the card and the printed report: an
       intercept below it is OLS rounding noise (think -1e-14), and printing
       it would dress noise up as a measured overhead. *)
    match model_intercept with
    | None -> equation slope
    | Some intercept when Float.(Float.abs intercept < 0.005) ->
      equation slope ^ if has_nuisance then " + …" else ""
    | Some intercept ->
      sprintf
        "y = %s + %s · x%s"
        (coefficient_str intercept)
        (coefficient_str slope)
        (if has_nuisance then " + …" else "")
  in
  let slope_label =
    match fit_line with
    | [] -> []
    | _ ->
      (* The plot's top-left corner: the fit runs from the origin up and to
         the right, and the dots hug it, so this corner never gets drawn
         over. With a baseline on the plate each line names itself. *)
      [ Svg.text
          ~attrs:
            [ Svg.x (origin_x +. 14.)
            ; Svg.y (plot_top +. 18.)
            ; Svg.font_size 14.
            ; Svg.fill "var(--color-accent-800)"
            ; Svg.attr "font-style" "italic"
            ]
          (match baseline_fit with
           | [] -> fit_equation
           | _ -> "this run " ^ fit_equation)
      ]
  in
  let baseline_label =
    match baseline_fit, baseline_slope with
    | _ :: _, Some baseline_slope ->
      [ Svg.text
          ~attrs:
            [ Svg.x (origin_x +. 14.)
            ; Svg.y (plot_top +. 36.)
            ; Svg.font_size 14.
            ; Svg.fill "var(--color-neutral-600)"
            ; Svg.attr "font-style" "italic"
            ]
          ("baseline " ^ equation baseline_slope)
      ]
    | _ -> []
  in
  (* Hollow, behind the fresh dots: the baseline reads as the ghost of the
     previous run, never fighting the run on show. *)
  let baseline_dots =
    Svg.g
      ~attrs:
        [ Svg.fill Svg.none
        ; Svg.stroke Svg.ink
        ; Svg.stroke_opacity 0.45
        ; Svg.stroke_width 1.4
        ]
      (List.map baseline_points ~f:(fun (px, py) ->
         Svg.node
           "circle"
           ~attrs:
             [ Svg.fattr "cx" (x_px px)
             ; Svg.fattr "cy" (y_px py)
             ; Svg.fattr "r" 3.5
             ]
           [ Svg.node
               "title"
               ~attrs:[]
               [ Vdom.Node.text
                   (sprintf
                      "baseline · runs %g — %s"
                      px
                      (Hum.metric_value ~metric py))
               ]
           ]))
  in
  (* A nuisance model's per-sample predictions as ghosts: hollow accent
     circles at (runs, ŷ) threading through the real dots — a k-predictor fit
     is not a line in runs-space, so tracking is shown rather than pretended.
     Ghosts outside the plate are skipped, not clipped. *)
  let ghost_dots =
    Svg.g
      ~attrs:
        [ Svg.fill Svg.none
        ; Svg.stroke "var(--color-accent)"
        ; Svg.stroke_width 1.5
        ; Svg.attr "opacity" "0.55"
        ]
      (List.filter ghost_points ~f:(fun (gx, gy) ->
         Float.(gx >= 0.)
         && Float.(gx <= x_top)
         && Float.(gy >= 0.)
         && Float.(gy <= y_ceiling))
       |> List.map ~f:(fun (gx, gy) ->
         Svg.node
           "circle"
           ~attrs:
             [ Svg.fattr "cx" (x_px gx)
             ; Svg.fattr "cy" (y_px gy)
             ; Svg.fattr "r" 3.5
             ]
           [ Svg.node
               "title"
               ~attrs:[]
               [ Vdom.Node.text
                   (sprintf "model %s" (Hum.metric_value ~metric gy))
               ]
           ]))
  in
  let dots =
    Svg.g
      ~attrs:[ Svg.fill Svg.ink ]
      (List.map points ~f:(fun (px, py) ->
         Svg.node
           "circle"
           ~attrs:
             [ Svg.fattr "cx" (x_px px)
             ; Svg.fattr "cy" (y_px py)
             ; Svg.fattr "r" 4.5
             ]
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
      ; Svg.attr
          "aria-label"
          (match baseline_fit, baseline_points with
           | [], [] ->
             "Scatter of samples with the fitted line through the origin"
           | _ ->
             "Scatter of samples with the fitted line through the origin, \
              over the previous run's samples and dashed fit")
      ]
    ((gridlines :: axes)
     @ [ tick_labels ]
     @ baseline_fit
     @ fit_line
     @ slope_label
     @ baseline_label
     @ [ baseline_dots; ghost_dots; dots ])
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

(* The plates volume's own spread: the shelf's distributions, promoted
   out of the regression books' margins into a full opening of their
   own. Left page, the size histograms — one per heap that saw blocks;
   right page, what the window's record constructions were made of. No
   regression lives here, so there is no chart, no fit and no
   next/previous — one plates volume per shelf, and the only way on is
   back out. *)
let allocations_view
  ~(wall : Trace_data.Wall.t)
  ~(shelf : Trace_data.Shelf.t)
  ~on_close
  =
  let histograms =
    List.filter_map shelf.sizes ~f:(fun (heap, buckets) ->
      match buckets with
      | [] -> None
      | buckets -> Some (size_histogram ~heap buckets))
  in
  let histograms =
    match histograms with
    | [] ->
      [ Vdom.Node.div
          ~attrs:
            [ Vdom.Attr.create
                "style"
                "margin-top:14px;font-size:13px;color:var(--color-neutral-700)"
            ]
          [ Vdom.Node.text "no sampled blocks in the measured window" ]
      ]
    | histograms -> histograms
  in
  let card =
    Vdom.Node.div
      ~attrs:[ Vdom.Attr.class_ "card" ]
      [ Vdom.Node.div
          ~attrs:[ Vdom.Attr.class_ "card-kicker" ]
          [ Vdom.Node.text "Current selection" ]
      ; Vdom.Node.div
          ~attrs:
            [ Vdom.Attr.class_ "card-title"
            ; Vdom.Attr.create "style" "font-size:24px"
            ]
          [ Vdom.Node.text shelf.function_name ]
      ; Vdom.Node.div
          ~attrs:
            [ Vdom.Attr.class_ "card-body"
            ; Vdom.Attr.create "style" "font-size:15px;line-height:1.6"
            ]
          [ Vdom.Node.div
              [ Vdom.Node.text (sprintf "%s:%d" wall.file shelf.line) ]
          ; Vdom.Node.div
              [ Vdom.Node.text "volume "
              ; Vdom.Node.create
                  "em"
                  ~attrs:[]
                  [ Vdom.Node.text "allocations" ]
              ]
          ]
      ; Vdom.Node.div
          ~attrs:[ Vdom.Attr.class_ "card-meta" ]
          [ Vdom.Node.text
              "distributions, not slopes — this volume has no thickness"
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
                ([ Vdom.Node.div
                     ~attrs:
                       [ Vdom.Attr.create
                           "style"
                           "display:flex;align-items:baseline;gap:16px;margin-bottom:2px"
                       ]
                     [ Vdom.Node.div
                         ~attrs:
                           [ Vdom.Attr.class_ "dialog-title"
                           ; Vdom.Attr.create "style" "font-size:30px"
                           ]
                         [ Vdom.Node.text
                             (shelf.function_name ^ " · allocations")
                         ]
                     ; Vdom.Node.span
                         ~attrs:[ Vdom.Attr.class_ "tag tag-accent" ]
                         [ Vdom.Node.text "plates open" ]
                     ]
                 ; Vdom.Node.div
                     ~attrs:
                       [ Vdom.Attr.create
                           "style"
                           "font-size:15px;color:var(--color-neutral-700);margin-bottom:14px"
                       ]
                     [ Vdom.Node.text
                         "The shelf's distributions — how many blocks of \
                          each size the measured window allocated, per \
                          heap. The scalar books next door keep the \
                          slopes; this volume keeps the shapes."
                     ]
                 ]
                 @ histograms)
            ; Vdom.Node.div
                ~attrs:[ Vdom.Attr.class_ "babel-dialog-right" ]
                [ card
                ; (if List.is_empty shelf.types
                   then Vdom.Node.none
                   else types_table shelf.types)
                ; Vdom.Node.div
                    ~attrs:[ Vdom.Attr.class_ "dialog-actions" ]
                    [ Vdom.Node.button
                        ~attrs:
                          [ Vdom.Attr.class_ "btn btn-ghost"
                          ; Vdom.Attr.on_click (fun _ -> on_close)
                          ]
                        [ Vdom.Node.text "Close" ]
                    ]
                ]
            ]
        ]
    ]
;;

(* The modal. [wall] provides context (the thickness scale); [shelf] is
   the open book's own shelf, passed in rather than looked up by name so
   duplicate function names can't resolve to the wrong one. *)
let regression_view
  ~(wall : Trace_data.Wall.t)
  ~(shelf : Trace_data.Shelf.t)
  ~(id : Book_id.t)
  ~on_close
  ~on_prev
  ~on_next
  =
  let value =
    List.Assoc.find shelf.per_call id.metric ~equal:String.equal
    |> Option.value ~default:0.
  in
  let points = points_of_samples shelf.samples ~metric:id.metric in
  let runs = List.map points ~f:fst in
  let min_runs =
    List.min_elt runs ~compare:Float.compare |> Option.value ~default:0.
  in
  let max_runs =
    List.max_elt runs ~compare:Float.compare |> Option.value ~default:0.
  in
  let model = Trace_data.Shelf.find_model shelf ~metric:id.metric in
  let model_nuisances =
    match model with None -> [] | Some fit -> nuisance_terms fit
  in
  let intercept =
    match model with
    | None -> 0.
    | Some fit ->
      Option.value
        (Trace_data.Fit.coefficient fit ~predictor:"one")
        ~default:0.
  in
  (* (runs, actual, predicted) per sample the model can score; samples
     missing a predictor or the response drop out of R² and the ghosts. *)
  let predictions =
    match model with
    | None -> []
    | Some fit ->
      List.filter_map shelf.samples ~f:(fun s ->
        match
          ( Trace_data.Sample.value s ~metric:id.metric
          , Trace_data.Fit.predict fit s )
        with
        | Some y, Some predicted -> Some (Float.of_int s.runs, y, predicted)
        | _ -> None)
  in
  let r2 =
    r_squared
      (match model with
       | None -> List.map points ~f:(fun (x, y) -> y, value *. x)
       | Some _ ->
         List.map predictions ~f:(fun (_, y, predicted) -> y, predicted))
  in
  let ghost_points =
    match model_nuisances with
    | [] -> []
    | _ :: _ ->
      List.map predictions ~f:(fun (x, _, predicted) -> x, predicted)
  in
  let baseline_slope =
    Trace_data.Shelf.baseline_slope shelf ~metric:id.metric
  in
  let baseline_points =
    match shelf.baseline with
    | None -> []
    | Some (b : Trace_data.Baseline.t) ->
      points_of_samples b.samples ~metric:id.metric
  in
  (* Scored the same way as [r2]: against the baseline's own selected model
     when the merge carried one, else against its through-origin slope.
     Mixing the two scorings would let an intercept the old fit charged read
     as a regression. *)
  let baseline_r2 =
    match baseline_slope, shelf.baseline with
    | None, _ | _, None -> None
    | Some slope, Some (b : Trace_data.Baseline.t) ->
      (match Trace_data.Baseline.find_model b ~metric:id.metric with
       | Some fit ->
         r_squared
           (List.filter_map b.samples ~f:(fun s ->
              match
                ( Trace_data.Sample.value s ~metric:id.metric
                , Trace_data.Fit.predict fit s )
              with
              | Some y, Some predicted -> Some (y, predicted)
              | _ -> None))
       | None ->
         r_squared
           (List.map baseline_points ~f:(fun (x, y) -> y, slope *. x)))
  in
  let title =
    id.function_name ^ " · " ^ Hum.metric_name ~metric:id.metric value
  in
  (* The delta card: what the re-bench changed for this metric. The movement
     is worded (down/up) as well as colored, and both fits' R² ride along — a
     cross-run comparison carries machine-state noise, and a slipping R² is
     how that shows. *)
  let delta_card =
    match baseline_slope with
    | None -> Vdom.Node.none
    | Some old_slope ->
      let movement =
        if Float.(old_slope < Trace_data.book_epsilon)
        then
          [ Vdom.Node.div
              [ Vdom.Node.text
                  "the baseline fit has no positive slope — no meaningful \
                   ratio"
              ]
          ]
        else (
          let pct = (value -. old_slope) /. old_slope *. 100. in
          let direction, css_class =
            if Float.(pct < 0.)
            then "down", "delta-better"
            else "up", "delta-worse"
          in
          let magnitude = Float.abs pct in
          let pct_str =
            if Float.(magnitude < 10.)
            then sprintf "%.1f%%" magnitude
            else sprintf "%.0f%%" magnitude
          in
          [ Vdom.Node.div
              [ Vdom.Node.text "per call "
              ; Vdom.Node.strong
                  ~attrs:[ Vdom.Attr.class_ css_class ]
                  [ Vdom.Node.text (sprintf "%s %s" direction pct_str) ]
              ]
          ])
      in
      let r2_line =
        Vdom.Node.div
          [ Vdom.Node.text
              (sprintf
                 "R² %s → %s"
                 (r_squared_string baseline_r2)
                 (r_squared_string r2))
          ]
      in
      Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "card" ]
        [ Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "card-kicker" ]
            [ Vdom.Node.text "Against the baseline" ]
        ; Vdom.Node.div
            ~attrs:
              [ Vdom.Attr.class_ "card-title"
              ; Vdom.Attr.create "style" "font-size:20px"
              ]
            [ Vdom.Node.text
                (sprintf
                   "%s → %s"
                   (Hum.metric_value ~metric:id.metric old_slope)
                   (Hum.metric_value ~metric:id.metric value))
            ]
        ; Vdom.Node.div
            ~attrs:
              [ Vdom.Attr.class_ "card-body"
              ; Vdom.Attr.create "style" "font-size:15px;line-height:1.6"
              ]
            (movement @ [ r2_line ])
        ; Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "card-meta" ]
            [ Vdom.Node.text
                (sprintf
                   "baseline: the previous run's %d samples, merged into \
                    this trace"
                   (List.length baseline_points))
            ]
        ]
  in
  (* What the model charged besides the slope: the per-batch overhead (when
     it clears the printed report's own 0.005 cutoff) and one line per
     nuisance term, all in the metric's unit. *)
  let model_detail_lines =
    match model with
    | None -> []
    | Some _ ->
      (if Float.(Float.abs intercept >= 0.005)
       then
         [ Vdom.Node.div
             [ Vdom.Node.text
                 (sprintf
                    "overhead %s /batch"
                    (Hum.metric_value ~metric:id.metric intercept))
             ]
         ]
       else [])
      @ List.map model_nuisances ~f:(fun (predictor, coefficient) ->
        Vdom.Node.div
          [ Vdom.Node.text
              (sprintf
                 "%s per %s"
                 (Hum.metric_value ~metric:id.metric coefficient)
                 predictor)
          ])
  in
  let model_meta =
    match model, model_nuisances with
    | Some (fit : Trace_data.Fit.t), _ :: _ ->
      [ Vdom.Node.div
          ~attrs:[ Vdom.Attr.class_ "card-meta" ]
          [ Vdom.Node.text
              ("model " ^ String.concat ~sep:" + " fit.predictors ^ " (BIC)")
          ]
      ]
    | _ -> []
  in
  let card =
    Vdom.Node.div
      ~attrs:[ Vdom.Attr.class_ "card" ]
      ([ Vdom.Node.div
           ~attrs:[ Vdom.Attr.class_ "card-kicker" ]
           [ Vdom.Node.text "Current selection" ]
       ; Vdom.Node.div
           ~attrs:
             [ Vdom.Attr.class_ "card-title"
             ; Vdom.Attr.create "style" "font-size:24px"
             ]
           [ Vdom.Node.text id.function_name ]
       ; Vdom.Node.div
           ~attrs:
             [ Vdom.Attr.class_ "card-body"
             ; Vdom.Attr.create "style" "font-size:15px;line-height:1.6"
             ]
           ([ Vdom.Node.div
                [ Vdom.Node.text (sprintf "%s:%d" wall.file shelf.line) ]
            ; Vdom.Node.div
                [ Vdom.Node.text "metric "
                ; Vdom.Node.create
                    "em"
                    ~attrs:[]
                    [ Vdom.Node.text
                        (Hum.metric_name ~metric:id.metric value)
                    ]
                ]
            ; Vdom.Node.div
                [ Vdom.Node.text "per call "
                ; Vdom.Node.strong
                    [ Vdom.Node.text
                        (Hum.metric_value ~metric:id.metric value)
                    ]
                ]
            ; Vdom.Node.div
                [ Vdom.Node.text (slope_line ~metric:id.metric value) ]
            ]
            @ model_detail_lines
            @ [ Vdom.Node.div
                  [ Vdom.Node.text
                      (sprintf
                         "samples %d · runs %g…%g"
                         (List.length points)
                         min_runs
                         max_runs)
                  ]
              ; Vdom.Node.div
                  [ Vdom.Node.text ("R² " ^ r_squared_string r2) ]
              ])
       ]
       @ model_meta
       @ [ Vdom.Node.div
             ~attrs:[ Vdom.Attr.class_ "card-meta" ]
             [ Vdom.Node.text
                 (sprintf
                    "thickness log₅ %.2f of %.2f on this wall"
                    (Trace_data.log5 value)
                    (Trace_data.max_log wall))
             ]
         ])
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
                    ~attrs:
                      [ Vdom.Attr.create
                          "style"
                          "display:flex;align-items:baseline;gap:16px;margin-bottom:2px"
                      ]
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
                        ("Raw samples as a scatter, the fitted line through \
                          the origin — x = runs per batch, y = the metric's \
                          total for that batch"
                         ^
                         if Option.is_some baseline_slope
                         then
                           ". The hollow dots and dashed fit are the \
                            baseline — the previous run of this function."
                         else "")
                    ]
                ; chart
                    ~metric:id.metric
                    ~slope:value
                    ~model
                    ~ghost_points
                    ~points
                    ~baseline_slope
                    ~baseline_points
                ]
            ; Vdom.Node.div
                ~attrs:[ Vdom.Attr.class_ "babel-dialog-right" ]
                [ card
                ; delta_card
                ; sample_table ~metric:id.metric ~points
                ; (if String.is_prefix id.metric ~prefix:"live_"
                      && not (List.is_empty shelf.leaks)
                   then leak_table shelf.leaks
                   else Vdom.Node.none)
                  (* the distributions - size histograms and the
                     per-type breakdown - live in the shelf's plates
                     volume now, not in every allocation book's margin *)
                ; Vdom.Node.div
                    ~attrs:[ Vdom.Attr.class_ "dialog-actions" ]
                    [ Vdom.Node.button
                        ~attrs:
                          [ Vdom.Attr.class_ "btn btn-secondary"
                          ; Vdom.Attr.on_click (fun _ -> on_prev)
                          ]
                        [ Vdom.Node.text "‹ Previous" ]
                    ; Vdom.Node.button
                        ~attrs:
                          [ Vdom.Attr.class_ "btn btn-secondary"
                          ; Vdom.Attr.on_click (fun _ -> on_next)
                          ]
                        [ Vdom.Node.text "Next ›" ]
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
    ]
;;

(* One door, two rooms: the sentinel plates volume opens its spread,
   every real metric opens its regression. *)
let view ~wall ~shelf ~(id : Book_id.t) ~on_close ~on_prev ~on_next =
  if String.equal id.metric Trace_data.allocations_metric
  then allocations_view ~wall ~shelf ~on_close
  else regression_view ~wall ~shelf ~id ~on_close ~on_prev ~on_next
;;
