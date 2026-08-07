open Core
open Virtual_dom
module Book_id = Trace_data.Book_id

(* The Shelf Lens: click a shelf on the case and the view zooms into that
   function's books alone. The shelf box is drawn only as wide as its books,
   so a three-book function gets a small intimate shelf and a seven-metric
   one fills the panel; every spine is big enough to read. Clicking a book
   opens its regression (Screen_book). *)

let base_y = 360.
let vb_h = 478.
let gap = 4.
let margin = 46.
let max_panel_w = 1080.

(* Books scale up to fill the panel, within taste: never smaller than the old
   wall-index scale, never so large that one book becomes a poster. *)
let scale_for total_thickness n_books =
  if Float.( <= ) total_thickness 0.
  then 2.9
  else (
    let gaps = Float.of_int (Int.max 0 (n_books - 1)) *. gap in
    Float.clamp_exn
      ((max_panel_w -. (2. *. margin) -. gaps) /. total_thickness)
      ~min:2.9
      ~max:5.5)
;;

let tone ~selected ~hot (book : Trace_data.Book.t) =
  if Option.value_map selected ~default:false ~f:(Book_id.equal book.id)
  then Art_books.Tone.Selected
  else if Option.value_map hot ~default:false ~f:(Book_id.equal book.id)
  then Art_books.Tone.Hot
  else Art_books.Tone.Normal
;;

let empty_shelf_note =
  Vdom.Node.div
    ~attrs:
      [ Vdom.Attr.class_ "lens-caption placeholder-note"
      ; Vdom.Attr.create "style" "text-align:center;padding:40px 0"
      ]
    [ Vdom.Node.text
        "No books on this shelf — every metric fitted to zero for this \
         function."
    ]
;;

let shelf_svg
  ~(shelf : Trace_data.Shelf.t)
  ~selected
  ~hot
  ~set_hover
  ~on_open_book
  =
  let books =
    Trace_data.books_of_shelf shelf
    |> List.stable_sort ~compare:(fun a b ->
      Float.compare b.Trace_data.Book.value a.Trace_data.Book.value)
  in
  let widths =
    List.map books ~f:(fun b -> Trace_data.thickness b.Trace_data.Book.value)
  in
  let scale =
    scale_for (List.sum (module Float) widths ~f:Fn.id) (List.length books)
  in
  let placed =
    List.folding_map
      books
      ~init:margin
      ~f:(fun x (book : Trace_data.Book.t) ->
        let w = Trace_data.thickness book.value *. scale in
        x +. w +. gap, (book, x, w))
  in
  let books_end =
    List.fold placed ~init:margin ~f:(fun acc (_, x, w) ->
      Float.max acc (x +. w))
  in
  (* The special volumes stand apart at the right end — a wider gap and
     plain unhatched spines. In order: the plates volume (gross
     distributions), the leak ledger (net retention) — both open their
     own spread on click — then the almanac (the summary metrics;
     hover-only, nothing to open). [claim] walks the free edge rightward
     as each present volume takes its slot. *)
  let summary_w = 88. in
  let special_w = 88. in
  let start_edge =
    if List.is_empty placed then margin else books_end +. 20.
  in
  let claim edge present =
    if present then Some edge, edge +. special_w +. 20. else None, edge
  in
  let allocations_x, edge = claim start_edge (Trace_data.has_allocations shelf) in
  let leaks_x, edge = claim edge (Trace_data.has_leaks shelf) in
  let summary_x, edge = claim edge (not (List.is_empty shelf.summary)) in
  let content_right =
    match allocations_x, leaks_x, summary_x with
    | None, None, None -> books_end
    | _ -> edge -. 20.
  in
  let vb_w = content_right +. margin in
  let book_nodes =
    List.map placed ~f:(fun ((book : Trace_data.Book.t), x, w) ->
      let seed =
        String.hash book.id.function_name + String.hash book.id.metric
      in
      let h = 288. +. (Svg.rand ~seed ~i:3 ~j:7 *. 18.) in
      let anchor_pct =
        ( Float.clamp_exn
            ((x +. (w /. 2.) +. 8.) /. vb_w *. 100.)
            ~min:5.
            ~max:95.
        , (base_y -. h -. 18.) /. vb_h *. 100. )
      in
      Art_books.render
        ~attrs:
          [ Svg.attr "cursor" "pointer"
          ; Vdom.Attr.on_click (fun _ -> on_open_book book.id)
          ; Vdom.Attr.on_mouseenter (fun _ ->
              set_hover (Some (book.id, anchor_pct)))
          ; Vdom.Attr.on_mouseleave (fun _ -> set_hover None)
          ]
        { x
        ; base_y
        ; w
        ; h
        ; top_dx = 12.
        ; top_dy = 10.
        ; tone = tone ~selected ~hot book
        ; label =
            Art_books.spine_label
              ~text:(Hum.metric_name ~metric:book.id.metric book.value)
              ~w
              ~h
              ~y_inset:16.
              ~max_size:20.
        ; label_y_inset = 16.
        ; hatch = (if Float.(w >= 44.) then Some "pglens" else None)
        ; hatch_inset = 8.
        ; bands = true
        })
  in
  let special_node ~x ~metric ~label ~seed_salt =
    match x with
    | None -> []
    | Some x ->
      let id =
        { Book_id.function_name = shelf.function_name
        ; line = shelf.line
        ; metric
        }
      in
      let seed = String.hash shelf.function_name + seed_salt in
      let h = 292. +. (Svg.rand ~seed ~i:7 ~j:3 *. 14.) in
      let anchor_pct =
        ( Float.clamp_exn
            ((x +. (special_w /. 2.) +. 8.) /. vb_w *. 100.)
            ~min:5.
            ~max:95.
        , (base_y -. h -. 18.) /. vb_h *. 100. )
      in
      let tone =
        match selected with
        | Some sel when Book_id.equal sel id -> Art_books.Tone.Selected
        | Some _ | None -> Art_books.Tone.Normal
      in
      [ Art_books.render
          ~attrs:
            [ Svg.attr "cursor" "pointer"
            ; Vdom.Attr.on_click (fun _ -> on_open_book id)
            ; Vdom.Attr.on_mouseenter (fun _ ->
                set_hover (Some (id, anchor_pct)))
            ; Vdom.Attr.on_mouseleave (fun _ -> set_hover None)
            ]
          { x
          ; base_y
          ; w = special_w
          ; h
          ; top_dx = 12.
          ; top_dy = 10.
          ; tone
          ; label =
              Art_books.spine_label
                ~text:label
                ~w:special_w
                ~h
                ~y_inset:16.
                ~max_size:20.
          ; label_y_inset = 16.
          ; hatch = None
          ; hatch_inset = 8.
          ; bands = true
          }
      ]
  in
  let allocations_node =
    special_node
      ~x:allocations_x
      ~metric:Trace_data.allocations_metric
      ~label:"allocations"
      ~seed_salt:1
  in
  let leaks_node =
    special_node
      ~x:leaks_x
      ~metric:Trace_data.leaks_metric
      ~label:"leaks"
      ~seed_salt:2
  in
  let summary_node =
    match summary_x with
    | None -> []
    | Some sx ->
      let seed = String.hash shelf.function_name in
      let h = 292. +. (Svg.rand ~seed ~i:11 ~j:5 *. 14.) in
      let anchor_pct =
        ( Float.clamp_exn
            ((sx +. (summary_w /. 2.) +. 8.) /. vb_w *. 100.)
            ~min:5.
            ~max:95.
        , (base_y -. h -. 18.) /. vb_h *. 100. )
      in
      [ Art_books.render
          ~attrs:
            [ Vdom.Attr.on_mouseenter (fun _ ->
                set_hover
                  (Some
                     ( { Book_id.function_name = shelf.function_name
                       ; line = shelf.line
                       ; metric = "summary"
                       }
                     , anchor_pct )))
            ; Vdom.Attr.on_mouseleave (fun _ -> set_hover None)
            ]
          { x = sx
          ; base_y
          ; w = summary_w
          ; h
          ; top_dx = 12.
          ; top_dy = 10.
          ; tone = Art_books.Tone.Normal
          ; label =
              Art_books.spine_label
                ~text:"summary"
                ~w:summary_w
                ~h
                ~y_inset:16.
                ~max_size:20.
          ; label_y_inset = 16.
          ; hatch = None
          ; hatch_inset = 8.
          ; bands = true
          }
      ]
  in
  (* Per-book figures under the board: the exact value over its log — the
     numbers behind each spine, mock screen 02's reading. The almanac's stats
     join the same rows as value over name (a max has no slope, so no log).
     Thin neighbours would print on top of each other, so figures drop to a
     second row when the first is occupied (and yield to the tooltip when
     both are). *)
  let figure_specs =
    List.map placed ~f:(fun ((book : Trace_data.Book.t), x, w) ->
      ( x +. (w /. 2.)
      , Hum.metric_value ~metric:book.id.metric book.value
      , sprintf "log₅ %.2f" (Trace_data.log5 book.value)
      , Option.value_map hot ~default:false ~f:(Book_id.equal book.id) ))
    @
    match summary_x with
    | None -> []
    | Some sx ->
      List.map shelf.summary ~f:(fun (name, v) ->
        sx +. (summary_w /. 2.), Hum.metric_value ~metric:name v, name, false)
  in
  let figures =
    let row_ends = Array.create ~len:2 Float.neg_infinity in
    List.concat_map figure_specs ~f:(fun (cx, value, label_line, is_hot) ->
      let est_w =
        Float.max
          (Float.of_int (String.length value) *. 8.2)
          (Float.of_int (String.length label_line) *. 6.4)
        +. 12.
      in
      let left = cx -. (est_w /. 2.) in
      let row =
        if Float.( >= ) left row_ends.(0)
        then Some 0
        else if Float.( >= ) left row_ends.(1)
        then Some 1
        else None
      in
      match row with
      | None -> []
      | Some row ->
        row_ends.(row) <- cx +. (est_w /. 2.);
        let y0 = base_y +. 46. +. (Float.of_int row *. 42.) in
        [ Svg.text
            ~attrs:
              [ Svg.x cx
              ; Svg.y y0
              ; Svg.font_size 17.
              ; Svg.attr "text-anchor" "middle"
              ; Svg.fill
                  (if is_hot then "var(--color-accent-2-700)" else Svg.ink)
              ]
            value
        ; Svg.text
            ~attrs:
              [ Svg.x cx
              ; Svg.y (y0 +. 20.)
              ; Svg.font_size 13.
              ; Svg.attr "text-anchor" "middle"
              ; Svg.fill "var(--color-neutral-700)"
              ]
            label_line
        ])
  in
  let frame =
    [ Svg.rect
        ~attrs:
          [ Svg.x 14.
          ; Svg.y 14.
          ; Svg.width (vb_w -. 28.)
          ; Svg.height (base_y -. 0.)
          ; Svg.fill Svg.none
          ; Svg.stroke Svg.ink
          ; Svg.stroke_width 4.
          ]
        ()
    ; Svg.rect
        ~attrs:
          [ Svg.x 22.
          ; Svg.y 22.
          ; Svg.width (vb_w -. 44.)
          ; Svg.height (base_y -. 16.)
          ; Svg.fill Svg.none
          ; Svg.stroke Svg.ink
          ; Svg.stroke_width 1.
          ]
        ()
    ]
  in
  let board =
    [ Svg.polygon
        ~attrs:[ Svg.fill "var(--color-neutral-200)" ]
        [ 22., base_y
        ; vb_w -. 22., base_y
        ; vb_w -. 12., base_y -. 9.
        ; 32., base_y -. 9.
        ]
    ; Svg.rect
        ~attrs:
          [ Svg.x 22.
          ; Svg.y base_y
          ; Svg.width (vb_w -. 44.)
          ; Svg.height 12.
          ; Svg.fill "var(--color-neutral-300)"
          ]
        ()
    ]
  in
  let svg =
    Svg.node
      "svg"
      ~attrs:
        [ Svg.viewbox ~min_x:0. ~min_y:0. ~w:vb_w ~h:vb_h
        ; Svg.attr
            "width"
            (sprintf "%d" (Float.to_int (Float.min vb_w max_panel_w)))
        ; Svg.attr "style" "display:block;max-width:100%"
        ; Svg.attr "role" "img"
        ; Svg.attr
            "aria-label"
            (sprintf
               "The %s shelf up close: one labelled book per metric"
               shelf.function_name)
        ]
      ((Svg.node
          "defs"
          ~attrs:[]
          [ Svg.page_pattern
              ~id:"pglens"
              ~cell:5.
              ~stroke_w:0.7
              ~opacity:0.16
          ]
        :: frame)
       @ [ Svg.g
             ~attrs:[ Svg.stroke Svg.ink; Svg.stroke_width 1.2 ]
             (book_nodes @ allocations_node @ leaks_node @ summary_node @ board)
         ]
       @ figures)
  in
  svg
;;

(* [row_pct] is the clicked shelf's vertical position in the case (0-100):
   the zoom animation grows the lens out of that shelf. The shelf itself is
   passed in (not looked up by name) so two bindings sharing a name can't
   open the wrong lens. *)
let view
  ~(wall : Trace_data.Wall.t)
  ~(shelf : Trace_data.Shelf.t)
  ~row_pct
  ~selected
  ~hot
  ~hover
  ~set_hover
  ~on_open_book
  ~on_close
  ~dimmed
  =
  let n_books = List.length (Trace_data.books_of_shelf shelf) in
  Vdom.Node.div
    ~attrs:
      [ Vdom.Attr.class_ "lens-backdrop"
      ; Vdom.Attr.on_click (fun _ -> on_close)
      ]
    [ Vdom.Node.div
        ~attrs:
          [ Vdom.Attr.class_
              (if dimmed then "lens-panel dimmed" else "lens-panel")
          ; Vdom.Attr.create
              "style"
              (sprintf "transform-origin: 50%% %.0f%%" row_pct)
          ; Vdom.Attr.on_click (fun _ -> Vdom.Effect.Stop_propagation)
          ]
        [ Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "lens-header" ]
            [ Vdom.Node.div
                ~attrs:[ Vdom.Attr.class_ "lens-title" ]
                [ Vdom.Node.text shelf.function_name ]
            ; Vdom.Node.span
                ~attrs:[ Vdom.Attr.class_ "tag tag-accent" ]
                [ Vdom.Node.text "shelf open" ]
            ; (match shelf.baseline with
               | None -> Vdom.Node.none
               | Some (_ : Trace_data.Baseline.t) ->
                 (* this shelf was re-benched: its open books compare against
                    the previous run *)
                 Vdom.Node.span
                   ~attrs:[ Vdom.Attr.class_ "tag tag-outline" ]
                   [ Vdom.Node.text "re-benched" ])
            ; Vdom.Node.div
                ~attrs:[ Vdom.Attr.class_ "lens-meta" ]
                [ Vdom.Node.text
                    (sprintf
                       "%s:%d · %d samples · %d %s"
                       wall.file
                       shelf.line
                       (List.length shelf.samples)
                       n_books
                       (if n_books = 1 then "book" else "books"))
                ]
            ; Vdom.Node.button
                ~attrs:
                  [ Vdom.Attr.class_ "btn btn-ghost lens-close"
                  ; Vdom.Attr.on_click (fun _ -> on_close)
                  ]
                [ Vdom.Node.text "Back to the case" ]
            ]
        ; Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "lens-caption" ]
            [ Vdom.Node.text
                ("Every metric this function printed, fattest to thinnest — \
                  the figures under the board are each book's per-call \
                  value over its log. Click a fitted book to open its \
                  regression."
                 ^
                 if List.is_empty shelf.summary
                 then ""
                 else
                   " The almanac at the right shelves the summary stats — \
                    no regression, so no opening it.")
            ]
        ; (if n_books = 0 && List.is_empty shelf.summary
           then empty_shelf_note
           else
             Vdom.Node.div
               ~attrs:[ Vdom.Attr.class_ "lens-shelf" ]
               [ Vdom.Node.div
                   ~attrs:[ Vdom.Attr.class_ "lens-shelf-inner" ]
                   [ shelf_svg ~shelf ~selected ~hot ~set_hover ~on_open_book
                   ; Screen_case.tooltip ~wall hover
                   ]
               ])
        ]
    ]
;;
