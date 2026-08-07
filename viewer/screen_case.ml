open Core
open Virtual_dom
module Book_id = Trace_data.Book_id

(* The Case: one wall of the room in elevation. A shelf per function, a book
   per metric, thickness the log of the fitted per-call slope. Clicking a
   shelf zooms into its lens (Screen_lens); a case page holds
   [shelves_per_case] shelves, and short pages are padded with placeholder
   shelves. Geometry matches the design handoff's 900x640 plate. *)

let vb_w = 900.
let vb_h = 640.
let first_board_y = 146.
let pitch = 104.
let x0 = 46.
let gap = 3.
let shelves_per_case = 5

(* Where a shelf row's band sits vertically, as a percent of the case — the
   lens zoom animation grows out of this point. *)
let row_origin_pct row =
  (first_board_y +. (pitch *. Float.of_int row) -. 48.) /. vb_h *. 100.
;;

type placed =
  { book : Trace_data.Book.t
  ; x : float
  ; w : float
  ; h : float
  }

let place_shelf ~seed (shelf : Trace_data.Shelf.t) =
  let books =
    Trace_data.books_of_shelf shelf
    |> List.stable_sort ~compare:(fun a b ->
      Float.compare b.Trace_data.Book.value a.Trace_data.Book.value)
  in
  List.folding_mapi books ~init:x0 ~f:(fun j x book ->
    let w = Trace_data.thickness book.Trace_data.Book.value in
    (* The board above hangs 96px over a book's base (104px pitch less its
       8px face), and the top face adds [top_dy]; heights stop at 86 so the
       tallest book still clears the shelf above it. *)
    let h = 76. +. (Svg.rand ~seed ~i:17 ~j *. 10.) in
    x +. w +. gap, { book; x; w; h })
;;

let tone ~selected ~hot (book : Trace_data.Book.t) =
  if Option.value_map selected ~default:false ~f:(Book_id.equal book.id)
  then Art_books.Tone.Selected
  else if Option.value_map hot ~default:false ~f:(Book_id.equal book.id)
  then Art_books.Tone.Hot
  else Art_books.Tone.Normal
;;

(* Tooltip anchors as percentages of the svg box, so no DOM measuring;
   clamped so tips over edge books stay inside the figure. *)
let anchor ~x ~w ~top_y =
  ( Float.clamp_exn ((x +. (w /. 2.) +. 8.) /. vb_w *. 100.) ~min:9. ~max:91.
  , (top_y -. 14.) /. vb_h *. 100. )
;;

let frame =
  [ Svg.g
      ~attrs:[ Svg.fill Svg.none; Svg.stroke Svg.ink ]
      [ Svg.polygon
          ~attrs:
            [ Svg.fill "var(--color-neutral-200)"; Svg.stroke_width 1.4 ]
          [ 30., 26.; 870., 26.; 890., 8.; 50., 8. ]
      ; Svg.polygon
          ~attrs:
            [ Svg.fill "var(--color-neutral-200)"; Svg.stroke_width 1.4 ]
          [ 870., 26.; 890., 8.; 890., 592.; 870., 610. ]
      ; Svg.rect
          ~attrs:
            [ Svg.x 30.
            ; Svg.y 26.
            ; Svg.width 840.
            ; Svg.height 584.
            ; Svg.stroke_width 5.
            ]
          ()
      ; Svg.rect
          ~attrs:
            [ Svg.x 40.
            ; Svg.y 36.
            ; Svg.width 820.
            ; Svg.height 564.
            ; Svg.stroke_width 1.
            ]
          ()
      ]
  ]
;;

let board ~y =
  [ Svg.polygon
      ~attrs:
        [ Svg.fill "var(--color-neutral-200)"
        ; Vdom.Attr.class_ "board-face"
        ]
      [ 40., y; 860., y; 872., y -. 8.; 52., y -. 8. ]
  ; Svg.rect
      ~attrs:
        [ Svg.x 40.
        ; Svg.y y
        ; Svg.width 820.
        ; Svg.height 8.
        ; Svg.fill "var(--color-neutral-300)"
        ]
      ()
  ]
;;

(* Width budgets for the shelf's text column, measured generously: the serif
   runs ~0.55em per character, and an early ellipsis beats ink crossing the
   case's frame. *)
let char_w_13 = 7.2
let char_w_20 = 11.

(* Any header line that would cross the inner frame is ellipsized rather than
   left to the viewport's clip. *)
let clip_text ~budget_px ~char_w text =
  let budget = Int.max 2 (Float.to_int (budget_px /. char_w)) in
  if String.length text <= budget
  then text
  else String.prefix text (budget - 1) ^ "…"
;;

(* The metrics line must never run past the case's inner frame: entries are
   added while they fit the width budget — which reserves room for the "+N
   more" suffix up front, so appending it can't overshoot. *)
let metrics_line_text ~budget_px entries =
  let char_w = char_w_13 in
  let suffix_reserve = String.length " · +99 more" in
  let budget = Float.to_int (budget_px /. char_w) - suffix_reserve in
  let sep = " · " in
  let rec take acc used = function
    | [] -> List.rev acc, 0
    | entry :: rest ->
      let cost =
        String.length entry
        + if List.is_empty acc then 0 else String.length sep
      in
      if used + cost > budget && not (List.is_empty acc)
      then List.rev acc, List.length rest + 1
      else take (entry :: acc) (used + cost) rest
  in
  let shown, dropped = take [] 0 entries in
  let text = String.concat ~sep shown in
  if dropped = 0 then text else sprintf "%s · +%d more" text dropped
;;

(* The hot callout under the same discipline: the flourish yields first, then
   the line falls back to a plain clipped value. *)
let hot_callout_text ~budget_px ~metric ~value =
  let char_w = char_w_13 in
  let budget = Float.to_int (budget_px /. char_w) in
  let base =
    sprintf
      "%s %s per call"
      (Hum.metric_name ~metric value)
      (Hum.metric_value ~metric value)
  in
  let full = base ^ " — the largest book on this shelf" in
  if String.length full <= budget
  then full
  else if String.length base <= budget
  then base
  else String.prefix base (max 1 (budget - 1)) ^ "…"
;;

let shelf_view
  ~(wall : Trace_data.Wall.t)
  ~selected
  ~hot
  ~set_hover
  ~on_open_shelf
  ~on_open_book
  ~row
  ~seed
  (shelf : Trace_data.Shelf.t)
  =
  let board_y = first_board_y +. (pitch *. Float.of_int row) in
  let placed = place_shelf ~seed shelf in
  let books =
    List.map placed ~f:(fun { book; x; w; h } ->
      let tone = tone ~selected ~hot book in
      let label =
        Art_books.spine_label
          ~text:(Hum.metric_name ~metric:book.id.metric book.value)
          ~w
          ~h
          ~y_inset:12.
          ~max_size:15.
      in
      Art_books.render
        ~attrs:
          [ Vdom.Attr.on_mouseenter (fun _ ->
              set_hover (Some (book.id, anchor ~x ~w ~top_y:(board_y -. h))))
          ; Vdom.Attr.on_mouseleave (fun _ -> set_hover None)
            (* a book is a door straight to its regression; only the shelf's
               blank paper opens the lens *)
          ; Vdom.Attr.on_click (fun _ ->
              Vdom.Effect.Many
                [ Vdom.Effect.Stop_propagation; on_open_book book.id ])
          ]
        { x
        ; base_y = board_y
        ; w
        ; h
        ; top_dx = 12.
        ; top_dy = 8.
        ; tone
        ; label
          (* the baseline clears the board's 8px front lip, so the first
             letter is whole without the hover lift *)
        ; label_y_inset = 12.
        ; hatch = (if Float.(w >= 40.) then Some "pg1" else None)
        ; hatch_inset = 4.
        ; bands = false
        })
  in
  let books_right =
    List.fold placed ~init:x0 ~f:(fun acc { x; w; _ } ->
      Float.max acc (x +. w +. 12.))
  in
  let tx = books_right +. 32. in
  (* The almanac: one banded book pinned at the shelf's right end holding the
     summary metrics — the stats no regression fits. Hover reads them; there
     is no regression behind it, so it opens nothing of its own. *)
  let summary_w = 26. in
  (* right edge at 844: the 12px top-face tip stays clear of the inner frame
     line at 860 *)
  let summary_x = 844. -. summary_w in
  let summary_book =
    if List.is_empty shelf.summary
    then []
    else (
      let h = 84. in
      [ Art_books.render
          ~attrs:
            [ Vdom.Attr.on_mouseenter (fun _ ->
                set_hover
                  (Some
                     ( { Book_id.function_name = shelf.function_name
                       ; line = shelf.line
                       ; metric = "summary"
                       }
                     , anchor ~x:summary_x ~w:summary_w ~top_y:(board_y -. h)
                     )))
            ; Vdom.Attr.on_mouseleave (fun _ -> set_hover None)
            ]
          { x = summary_x
          ; base_y = board_y
          ; w = summary_w
          ; h
          ; top_dx = 12.
          ; top_dy = 8.
          ; tone = Art_books.Tone.Normal
          ; label =
              Art_books.spine_label
                ~text:"summary"
                ~w:summary_w
                ~h
                ~y_inset:12.
                ~max_size:15.
          ; label_y_inset = 12.
          ; hatch = None
          ; hatch_inset = 4.
          ; bands = true
          }
      ])
  in
  (* The clickable special volumes: the plates volume (gross — block
     sizes per heap and the record-type breakdown) and the leak ledger
     (net — what stayed outstanding, by allocating line). Unlike the
     almanac each takes a click: a table with a time axis is a whole
     spread, not one number to hover. They stack leftward off the
     almanac, so the special volumes bookend the metric row. *)
  let special_volume ~metric ~label ~x =
    let w = 26. in
    let h = 84. in
    let id =
      { Book_id.function_name = shelf.function_name
      ; line = shelf.line
      ; metric
      }
    in
    let tone =
      match selected with
      | Some sel when Book_id.equal sel id -> Art_books.Tone.Selected
      | Some _ | None -> Art_books.Tone.Normal
    in
    Art_books.render
      ~attrs:
        [ Vdom.Attr.on_mouseenter (fun _ ->
            set_hover (Some (id, anchor ~x ~w ~top_y:(board_y -. h))))
        ; Vdom.Attr.on_mouseleave (fun _ -> set_hover None)
        ; Vdom.Attr.on_click (fun _ ->
            Vdom.Effect.Many
              [ Vdom.Effect.Stop_propagation; on_open_book id ])
        ]
      { x
      ; base_y = board_y
      ; w
      ; h
      ; top_dx = 12.
      ; top_dy = 8.
      ; tone
      ; label = Art_books.spine_label ~text:label ~w ~h ~y_inset:12. ~max_size:15.
      ; label_y_inset = 12.
      ; hatch = None
      ; hatch_inset = 4.
      ; bands = true
      }
  in
  let special_w = 26. in
  let next_left =
    if List.is_empty shelf.summary then 844. else summary_x -. 10.
  in
  let leaks_x = next_left -. special_w in
  let leaks_book, next_left =
    if Trace_data.has_leaks shelf
    then
      ( [ special_volume ~metric:Trace_data.leaks_metric ~label:"leaks" ~x:leaks_x ]
      , leaks_x -. 10. )
    else [], next_left
  in
  let allocations_x = next_left -. special_w in
  let allocations_book =
    if Trace_data.has_allocations shelf
    then
      [ special_volume
          ~metric:Trace_data.allocations_metric
          ~label:"allocations"
          ~x:allocations_x
      ]
    else []
  in
  (* Text stops short of whichever special volume stands leftmost. *)
  let text_right =
    if Trace_data.has_allocations shelf
    then allocations_x -. 16.
    else if Trace_data.has_leaks shelf
    then leaks_x -. 16.
    else if List.is_empty shelf.summary
    then 850.
    else summary_x -. 16.
  in
  let hot_here =
    Option.bind hot ~f:(fun hot_id ->
      List.find placed ~f:(fun p -> Book_id.equal p.book.id hot_id))
  in
  let metrics_line =
    match hot_here with
    | Some { book; _ } ->
      Svg.text
        ~attrs:
          [ Svg.x tx
          ; Svg.y (board_y -. 13.)
          ; Svg.font_size 13.
          ; Svg.fill "var(--color-accent-2-700)"
          ]
        (hot_callout_text
           ~budget_px:(text_right -. tx)
           ~metric:book.id.metric
           ~value:book.value)
    | None ->
      Svg.text
        ~attrs:
          [ Svg.x tx
          ; Svg.y (board_y -. 13.)
          ; Svg.font_size 13.
          ; Svg.fill "var(--color-neutral-700)"
          ]
        (metrics_line_text
           ~budget_px:(text_right -. tx)
           (List.map placed ~f:(fun { book; _ } ->
              sprintf
                "%s %s"
                (Hum.metric_name ~metric:book.id.metric book.value)
                (Hum.metric_value ~metric:book.id.metric book.value))))
  in
  Svg.g
    ~key:(sprintf "shelf-%s-%d" shelf.function_name shelf.line)
    ~attrs:
      [ Vdom.Attr.class_ "shelf-row"
      ; Vdom.Attr.on_click (fun _ -> on_open_shelf shelf)
      ]
    [ (* an invisible hit area: SVG groups only catch clicks where children
         paint, and a shelf should open from anywhere on its row *)
      Svg.rect
        ~attrs:
          [ Svg.x 41.
          ; Svg.y (board_y -. 97.)
          ; Svg.width 818.
          ; Svg.height 104.
          ; Svg.fill "transparent"
          ; Svg.stroke Svg.none
          ]
        ()
    ; Svg.g
        ~attrs:[ Svg.stroke Svg.ink; Svg.stroke_width 1.2 ]
        (books @ allocations_book @ leaks_book @ summary_book @ board ~y:board_y)
    ; Svg.g
        ~attrs:[ Svg.stroke Svg.none ]
        [ Svg.text
            ~attrs:
              [ Svg.x tx
              ; Svg.y (board_y -. 56.)
              ; Svg.font_size 20.
              ; Svg.fill Svg.ink
              ; Vdom.Attr.class_ "shelf-fn"
              ]
            (clip_text
               ~budget_px:(text_right -. tx)
               ~char_w:char_w_20
               shelf.function_name)
        ; Svg.text
            ~attrs:
              [ Svg.x tx
              ; Svg.y (board_y -. 34.)
              ; Svg.font_size 13.
              ; Svg.fill "var(--color-neutral-700)"
              ]
            (clip_text
               ~budget_px:(text_right -. tx)
               ~char_w:char_w_13
               (sprintf
                  "%s:%d · %d samples%s"
                  wall.file
                  shelf.line
                  (List.length shelf.samples)
                  (* the changed marker: this shelf was re-benched and its
                     books carry a baseline to compare against *)
                  (if Option.is_some shelf.baseline
                   then " · re-benched"
                   else "")))
        ; metrics_line
        ]
    ]
;;

(* A shelf with no function yet: the board and a quiet note. *)
let placeholder_shelf ~row =
  let board_y = first_board_y +. (pitch *. Float.of_int row) in
  Svg.g
    ~key:(sprintf "placeholder-%d" row)
    ~attrs:[]
    [ Svg.g
        ~attrs:[ Svg.stroke Svg.ink; Svg.stroke_width 1.2 ]
        (board ~y:board_y)
    ; Svg.text
        ~attrs:
          [ Svg.x 70.
          ; Svg.y (board_y -. 40.)
          ; Svg.font_size 15.
          ; Svg.fill "var(--color-neutral-500)"
          ; Svg.attr "font-style" "italic"
          ; Vdom.Attr.class_ "placeholder-note"
          ]
        "an empty shelf — the next let%profile binding lands here"
    ]
;;

let tooltip ~(wall : Trace_data.Wall.t) hover =
  match hover with
  | None -> Vdom.Node.none
  | Some ((id : Book_id.t), (px, py)) ->
    let shelf =
      Trace_data.find_shelf_at
        wall
        ~function_name:id.function_name
        ~line:id.line
    in
    let value =
      Option.bind shelf ~f:(fun shelf ->
        List.Assoc.find
          shelf.Trace_data.Shelf.per_call
          id.metric
          ~equal:String.equal)
    in
    let text =
      if String.equal id.metric "summary"
      then (
        (* the almanac's tip reads out every summary stat it shelves *)
        let entries =
          match shelf with
          | None -> []
          | Some shelf ->
            List.map shelf.Trace_data.Shelf.summary ~f:(fun (name, v) ->
              sprintf "%s %s" name (Hum.metric_value ~metric:name v))
        in
        match entries with
        | [] -> sprintf "%s · summary" id.function_name
        | _ ->
          sprintf
            "%s · %s"
            id.function_name
            (String.concat ~sep:" · " entries))
      else if String.equal id.metric Trace_data.leaks_metric
      then (
        (* the ledger's tip: how many lines still hold memory, and the
           worst rate — the number that separates leak from kept-once *)
        match shelf with
        | None -> sprintf "%s · leaks" id.function_name
        | Some shelf ->
          let sites = List.length shelf.Trace_data.Shelf.leaks in
          let top_rate =
            List.hd shelf.Trace_data.Shelf.leaks
            |> Option.bind ~f:(fun (l : Trace_data.Leak.t) -> l.rate)
          in
          sprintf
            "%s · %d %s still holding%s — click for the ledger"
            id.function_name
            sites
            (if sites = 1 then "line" else "lines")
            (match top_rate with
             | None -> ""
             | Some rate -> sprintf " · top rate %s w/call" (Hum.sig3 rate)))
      else if String.equal id.metric Trace_data.allocations_metric
      then (
        (* the plates volume's tip counts what the spread holds *)
        match shelf with
        | None -> sprintf "%s · allocations" id.function_name
        | Some shelf ->
          let blocks =
            List.sum
              (module Int)
              shelf.Trace_data.Shelf.sizes
              ~f:(fun (_, buckets) ->
                List.sum
                  (module Int)
                  buckets
                  ~f:(fun b -> b.Trace_data.Size_bucket.count))
          in
          let types = List.length shelf.Trace_data.Shelf.types in
          sprintf
            "%s · %s blocks by size · %d record %s — click for the spread"
            id.function_name
            (Hum.grouped_int (Float.of_int blocks))
            types
            (if types = 1 then "type" else "types"))
      else (
        match value with
        | Some v ->
          sprintf
            "%s · %s — %s per call"
            id.function_name
            (Hum.metric_name ~metric:id.metric v)
            (Hum.metric_value ~metric:id.metric v)
        | None -> sprintf "%s · %s" id.function_name id.metric)
    in
    Vdom.Node.div
      ~attrs:
        [ Vdom.Attr.class_ "tooltip"
        ; Vdom.Attr.create "style" (sprintf "left:%.2f%%;top:%.2f%%" px py)
        ]
      [ Vdom.Node.text text ]
;;

(* [page_shelves] are this case's shelves, [first_row_index] their global
   position (seeds stay stable across pages). Short pages pad with
   placeholder shelves up to the case's five. *)
let case_svg
  ~wall
  ~page_shelves
  ~first_row_index
  ~selected
  ~hot
  ~set_hover
  ~on_open_shelf
  ~on_open_book
  =
  let shelves =
    List.mapi page_shelves ~f:(fun row shelf ->
      shelf_view
        ~wall
        ~selected
        ~hot
        ~set_hover
        ~on_open_shelf
        ~on_open_book
        ~row
        ~seed:(1 + first_row_index + row)
        shelf)
  in
  let placeholders =
    List.range (List.length page_shelves) shelves_per_case
    |> List.map ~f:(fun row -> placeholder_shelf ~row)
  in
  Svg.node
    "svg"
    ~attrs:
      [ Svg.viewbox ~min_x:0. ~min_y:0. ~w:vb_w ~h:vb_h
      ; Svg.attr "width" "100%"
      ; Svg.attr "style" "display:block"
      ; Svg.attr "role" "img"
      ; Svg.attr
          "aria-label"
          "A bookcase drawn in elevation: one shelf per function, one book \
           per metric"
      ]
    ((Svg.node
        "defs"
        ~attrs:[]
        [ Svg.page_pattern ~id:"pg1" ~cell:4. ~stroke_w:0.6 ~opacity:0.18 ]
      :: frame)
     @ shelves
     @ placeholders)
;;

let aside ~trace ~(wall : Trace_data.Wall.t) ~hot:_ ~on_pick_wall =
  let files =
    List.map trace.Trace_data.walls ~f:(fun w -> w.Trace_data.Wall.file)
  in
  let books = Trace_data.books_of_wall wall in
  let by_value =
    List.sort books ~compare:(fun a b ->
      Float.compare a.Trace_data.Book.value b.Trace_data.Book.value)
  in
  (* Bare counters read as naked numbers ("1.00"), so the note names the
     metric; timed and word metrics already carry their unit. *)
  let noted_value (b : Trace_data.Book.t) =
    let value = Hum.metric_value ~metric:b.id.metric b.value in
    if String.equal b.id.metric "nanos" || Hum.is_words b.id.metric
    then value
    else value ^ " " ^ b.id.metric
  in
  let span_note =
    match List.hd by_value, List.last by_value with
    | Some lo, Some hi ->
      sprintf
        "Thickness is the fitted slope on a log scale: this wall spans %s \
         to %s."
        (noted_value lo)
        (noted_value hi)
    | _ ->
      "Thickness is the fitted slope on a log scale. A floor keeps thin \
       books clickable; a ceiling keeps fat ones on the shelf."
  in
  Vdom.Node.div
    ~attrs:[ Vdom.Attr.class_ "aside" ]
    [ Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "kicker" ]
        [ Vdom.Node.text "The room · descending the call tree" ]
    ; Art_room.figure ~files ~current:wall.file ~on_pick:on_pick_wall
      (* The wall's core takeaways, tallied from its samples: how much data
         stands behind the drawing, and the per-call extremes. *)
    ; Vdom.Node.p
        [ Vdom.Node.text
            (sprintf
               "This wall holds %d %s, %d books, and %s samples."
               (List.length wall.shelves)
               (if List.length wall.shelves = 1 then "shelf" else "shelves")
               (List.length books)
               (Hum.grouped_int
                  (Float.of_int
                     (List.sum
                        (module Int)
                        wall.shelves
                        ~f:(fun (s : Trace_data.Shelf.t) ->
                          List.length s.samples)))))
        ]
    ; (let per_call_nanos =
         List.filter_map wall.shelves ~f:(fun (s : Trace_data.Shelf.t) ->
           List.Assoc.find s.per_call "nanos" ~equal:String.equal
           |> Option.map ~f:(fun v -> s.function_name, v))
       in
       let compare_snd a b = Float.compare (snd a) (snd b) in
       match
         ( List.max_elt per_call_nanos ~compare:compare_snd
         , List.min_elt per_call_nanos ~compare:compare_snd )
       with
       | Some (slow_fn, slow_v), Some (fast_fn, fast_v)
         when not (String.equal slow_fn fast_fn) ->
         (* two <p> nodes: a "\n" inside an HTML text node collapses to a
            space, so the break has to be structural *)
         Vdom.Node.div
           [ Vdom.Node.p
               [ Vdom.Node.text
                   (sprintf "Slowest: %s at %s" slow_fn (Hum.nanos slow_v))
               ]
           ; Vdom.Node.p
               [ Vdom.Node.text
                   (sprintf "Fastest: %s at %s." fast_fn (Hum.nanos fast_v))
               ]
           ]
       | Some (fn, v), _ ->
         Vdom.Node.p
           [ Vdom.Node.text (sprintf "Per call: %s at %s." fn (Hum.nanos v))
           ]
       | None, _ -> Vdom.Node.none)
    ; Vdom.Node.p [ Vdom.Node.text span_note ]
    ; Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "tag-row" ]
        [ Vdom.Node.span
            ~attrs:[ Vdom.Attr.class_ "tag tag-accent" ]
            [ Vdom.Node.text "open book" ]
        ; Vdom.Node.span
            ~attrs:[ Vdom.Attr.class_ "tag tag-accent-2" ]
            [ Vdom.Node.text "hot book" ]
        ; Vdom.Node.span
            ~attrs:[ Vdom.Attr.class_ "tag tag-outline" ]
            [ Vdom.Node.text "log thickness" ]
        ]
    ]
;;

let view
  ~trace
  ~wall
  ~page_shelves
  ~first_row_index
  ~selected
  ~hot
  ~hover
  ~set_hover
  ~on_open_shelf
  ~on_open_book
  ~on_pick_wall
  =
  Vdom.Node.div
    ~attrs:[ Vdom.Attr.class_ "case-grid" ]
    [ Vdom.Node.div
        [ Vdom.Node.div
            ~attrs:[ Vdom.Attr.create "style" "position:relative" ]
            [ case_svg
                ~wall
                ~page_shelves
                ~first_row_index
                ~selected
                ~hot
                ~set_hover
                ~on_open_shelf
                ~on_open_book
            ; tooltip ~wall hover
            ]
        ; Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "fig-caption" ]
            [ Vdom.Node.text
                "Shelf = function · book = one metric · thickness = log of \
                 the fitted per-call slope · every shelf shelves fattest to \
                 thinnest · a zero metric prints no book · the banded books \
                 at the right end are the special volumes: allocations (the \
                 size and record-type distributions), leaks (what stayed \
                 outstanding, by line) — both open on click — and the \
                 almanac (the stats no regression fits; hover) · click a \
                 book to open its regression, the shelf's blank paper to \
                 look through its lens"
            ]
        ]
    ; aside ~trace ~wall ~hot ~on_pick_wall
    ]
;;
