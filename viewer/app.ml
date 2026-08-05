open Core
open Bonsai_web
module Book_id = Trace_data.Book_id

(* The viewer's state and page assembly. One state machine with an action per
   concern, so a hover leaving late can never clobber a click that just
   opened a lens or a book. Navigation nests: case → shelf lens → open book;
   closing each layer returns to the one beneath. *)

module State = struct
  type t =
    { wall :
        string option (* None until the user picks; falls back to first *)
    ; page : int (* which case of the wall's shelves is on show *)
    ; lens : (string * int * float) option
        (* open shelf: function name, line (names can repeat), row y-percent *)
    ; selected : Book_id.t option
    ; hover : (Book_id.t * (float * float)) option
    ; search : string (* the catalogue query; "" when the box is idle *)
    }
  [@@deriving equal, sexp_of]

  let default =
    { wall = None
    ; page = 0
    ; lens = None
    ; selected = None
    ; hover = None
    ; search = ""
    }
  ;;
end

module Action = struct
  type t =
    | Pick_wall of string
    | Set_page of int
    | Open_lens of string * int * float
    | Close_lens
    | Open_book of Book_id.t
    | Close_book
    | Next_book of Book_id.t
    | Prev_book of Book_id.t
    | Hover of (Book_id.t * (float * float)) option
    | Set_search of string
  [@@deriving sexp_of]
end

type remote =
  | Loading
  | Failed of string
  | Loaded of Trace_data.t

(* "Next book" and "Previous book" page through the shelf the open book sits
   on, in the shelf's own thickness order, wrapping at either end. *)
let step_on_shelf (shelf : Trace_data.Shelf.t) (id : Book_id.t) ~delta =
  let books =
    Trace_data.books_of_shelf shelf
    |> List.stable_sort ~compare:(fun a b ->
      Float.compare b.Trace_data.Book.value a.Trace_data.Book.value)
    |> List.map ~f:(fun b -> b.Trace_data.Book.id)
  in
  match List.findi books ~f:(fun _ b -> Book_id.equal b id) with
  | None -> id
  | Some (i, _) ->
    let n = List.length books in
    List.nth_exn books ((((i + delta) mod n) + n) mod n)
;;

(* The lens names the open shelf; resolve it against the current wall. *)
let lens_shelf (wall : Trace_data.Wall.t) = function
  | None -> None
  | Some (function_name, line, _) ->
    Trace_data.find_shelf_at wall ~function_name ~line
;;

let step_book ~trace_var (state : State.t) (id : Book_id.t) ~delta =
  match Bonsai.Expert.Var.get trace_var with
  | Loaded trace ->
    let shelf =
      Option.bind state.wall ~f:(fun file ->
        Trace_data.find_wall trace ~file)
      |> (fun o -> Option.first_some o (List.hd trace.walls))
      |> Option.bind ~f:(fun wall ->
        (* no lens open when the book came straight off the case; the id
           carries the line, so duplicate names still land right *)
        match lens_shelf wall state.lens with
        | Some shelf -> Some shelf
        | None ->
          Trace_data.find_shelf_at
            wall
            ~function_name:id.Book_id.function_name
            ~line:id.Book_id.line)
    in
    (match shelf with
     | Some shelf ->
       { state with selected = Some (step_on_shelf shelf id ~delta) }
     | None -> state)
  | Loading | Failed _ -> state
;;

let apply_action
  ~trace_var
  (_ctx : _ Bonsai.Apply_action_context.t)
  (state : State.t)
  : Action.t -> State.t
  = function
  | Pick_wall file ->
    { wall = Some file
    ; page = 0
    ; lens = None
    ; selected = None
    ; hover = None
    ; search = ""
    }
  | Set_page page -> { state with page; hover = None }
  | Open_lens (function_name, line, row_pct) ->
    { state with lens = Some (function_name, line, row_pct); hover = None }
  | Close_lens -> { state with lens = None; selected = None; hover = None }
  | Open_book id -> { state with selected = Some id; hover = None }
  | Close_book -> { state with selected = None }
  | Next_book id -> step_book ~trace_var state id ~delta:1
  | Prev_book id -> step_book ~trace_var state id ~delta:(-1)
  | Hover hover -> { state with hover }
  | Set_search search -> { state with search }
;;

let pages_of (wall : Trace_data.Wall.t) =
  List.chunks_of wall.shelves ~length:Screen_case.shelves_per_case
;;

(* The catalogue: one box above the case that searches rooms (files) and
   shelves (functions) together, case-insensitively. Picking a file hit opens
   its wall; a function hit opens its shelf's lens, with the case behind it
   paged to the right spot. Enter takes the top hit. Navigating clears the
   query ([Pick_wall] resets [search]), so the drawer closes itself. *)
let search_box ~(trace : Trace_data.t) ~search ~inject =
  let query = String.lowercase (String.strip search) in
  let wall_jump file =
    Vdom.Effect.Many
      [ inject (Action.Pick_wall file); inject (Action.Set_page 0) ]
  in
  let shelf_jump file (s : Trace_data.Shelf.t) index_in_wall =
    Vdom.Effect.Many
      [ inject (Action.Pick_wall file)
      ; inject
          (Action.Set_page (index_in_wall / Screen_case.shelves_per_case))
      ; inject
          (Action.Open_lens
             ( s.function_name
             , s.line
             , Screen_case.row_origin_pct
                 (index_in_wall mod Screen_case.shelves_per_case) ))
      ]
  in
  let hits =
    if String.is_empty query
    then []
    else (
      let wall_hits =
        List.filter_map
          trace.Trace_data.walls
          ~f:(fun (w : Trace_data.Wall.t) ->
            if String.is_substring (String.lowercase w.file) ~substring:query
            then Some (w.file, "a wall of the room", wall_jump w.file)
            else None)
      in
      let shelf_hits =
        List.concat_map
          trace.Trace_data.walls
          ~f:(fun (w : Trace_data.Wall.t) ->
            List.filter_mapi w.shelves ~f:(fun i (s : Trace_data.Shelf.t) ->
              if String.is_substring
                   (String.lowercase s.function_name)
                   ~substring:query
              then Some (s.function_name, w.file, shelf_jump w.file s i)
              else None))
      in
      List.take (wall_hits @ shelf_hits) 8)
  in
  let results =
    match hits with
    | [] when String.is_empty query -> []
    | [] ->
      [ Vdom.Node.div
          ~attrs:[ Vdom.Attr.class_ "search-results" ]
          [ Vdom.Node.div
              ~attrs:[ Vdom.Attr.class_ "search-empty" ]
              [ Vdom.Node.text "no such room in this library" ]
          ]
      ]
    | hits ->
      [ Vdom.Node.div
          ~attrs:[ Vdom.Attr.class_ "search-results" ]
          (List.map hits ~f:(fun (title, note, jump_to) ->
             Vdom.Node.button
               ~attrs:
                 [ Vdom.Attr.class_ "search-hit"
                 ; Vdom.Attr.on_click (fun _ -> jump_to)
                 ]
               [ Vdom.Node.text title
               ; Vdom.Node.span
                   ~attrs:[ Vdom.Attr.class_ "hit-note" ]
                   [ Vdom.Node.text note ]
               ]))
      ]
  in
  let enter_takes_top_hit =
    Vdom.Attr.on_keydown (fun ev ->
      match hits with
      | (_, _, jump_to) :: _ when ev##.keyCode = 13 -> jump_to
      | _ -> Vdom.Effect.Ignore)
  in
  Vdom.Node.div
    ~attrs:[ Vdom.Attr.class_ "search" ]
    (Vdom.Node.input
       ~attrs:
         [ Vdom.Attr.class_ "search-input"
         ; Vdom.Attr.type_ "search"
         ; Vdom.Attr.placeholder "find a room or shelf…"
         ; Vdom.Attr.value_prop search
         ; Vdom.Attr.on_input (fun _ text -> inject (Action.Set_search text))
         ; enter_takes_top_hit
         ]
       ()
     :: results)
;;

let header ~(wall : Trace_data.Wall.t) ~page ~n_pages ~search_node ~inject =
  let pager =
    if n_pages <= 1
    then Vdom.Node.none
    else (
      let nav delta label =
        let target = page + delta in
        let enabled = target >= 0 && target < n_pages in
        Vdom.Node.button
          ~attrs:
            [ Vdom.Attr.class_ "seg-opt"
            ; Vdom.Attr.create
                "aria-label"
                (if delta < 0 then "previous case" else "next case")
            ; (if enabled
               then
                 Vdom.Attr.on_click (fun _ ->
                   inject (Action.Set_page target))
               else Vdom.Attr.create "disabled" "")
            ]
          [ Vdom.Node.text label ]
      in
      Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "seg"; Vdom.Attr.create "role" "group" ]
        [ nav (-1) "‹"
        ; Vdom.Node.span
            ~attrs:
              [ Vdom.Attr.class_ "seg-opt"
              ; Vdom.Attr.create "style" "cursor:default;pointer-events:none"
              ]
            [ Vdom.Node.text (sprintf "case %d of %d" (page + 1) n_pages) ]
        ; nav 1 "›"
        ])
  in
  Vdom.Node.create
    "header"
    ~attrs:[ Vdom.Attr.class_ "screen-header" ]
    [ Vdom.Node.h1 [ Vdom.Node.text "Babel Bench" ]
    ; Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "screen-caption" ]
        [ Vdom.Node.text
            (sprintf
               "%s — %d %s"
               wall.file
               (List.length wall.shelves)
               (if List.length wall.shelves = 1 then "shelf" else "shelves"))
        ]
    ; Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "header-spacer" ]
        [ search_node; pager ]
    ]
;;

(* The dark library doubles as the hosted page's front door: a trace can be
   dropped anywhere on the page or picked with the button, and it is parsed
   entirely in the browser. [load_file] is the IO callback (FileReader lives
   in [Main]); the drop target itself is the whole document, wired there too. *)
let empty_state ~detail ~load_file =
  let file_input =
    Vdom.Node.create
      "label"
      ~attrs:[ Vdom.Attr.class_ "btn btn-secondary" ]
      [ Vdom.Node.text "Choose babel_trace.json…"
      ; Vdom.Node.input
          ~attrs:
            [ Vdom.Attr.type_ "file"
            ; Vdom.Attr.create "accept" ".json,application/json"
            ; Vdom.Attr.create "style" "display:none"
            ; Vdom.Attr.on_file_input (fun ev files ->
                (* grab the file first — clearing the input empties the live
                   FileList *)
                let file = Js_of_ocaml.Js.Opt.to_option (files##item 0) in
                (* then clear the value: browsers fire no event when the same
                   path is picked twice, and re-picking a just- regenerated
                   babel_trace.json is this page's main loop *)
                Js_of_ocaml.Js.Opt.iter ev##.target (fun target ->
                  Js_of_ocaml.Js.Opt.iter
                    (Js_of_ocaml.Dom_html.CoerceTo.input target)
                    (fun input -> input##.value := Js_of_ocaml.Js.string ""));
                match file with
                | Some file -> load_file file
                | None -> Vdom.Effect.Ignore)
            ]
          ()
      ]
  in
  Vdom.Node.div
    ~attrs:[ Vdom.Attr.class_ "sheet" ]
    [ Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "screen-kicker" ]
        [ Vdom.Node.text "Babel Bench" ]
    ; Vdom.Node.h1 [ Vdom.Node.text "The library is dark" ]
    ; Vdom.Node.p
        ~attrs:[ Vdom.Attr.class_ "empty-note" ]
        [ Vdom.Node.text detail ]
    ; Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "drop-zone" ]
        [ Vdom.Node.div
            ~attrs:[ Vdom.Attr.class_ "drop-zone-title" ]
            [ Vdom.Node.text "Drop a babel_trace.json anywhere on this page"
            ]
        ; file_input
        ; Vdom.Node.p
            ~attrs:[ Vdom.Attr.class_ "drop-zone-note" ]
            [ Vdom.Node.text
                "The trace is read right here in the browser — it never \
                 leaves your machine."
            ]
        ]
    ; Vdom.Node.p
        ~attrs:[ Vdom.Attr.class_ "empty-note" ]
        [ Vdom.Node.text
            "To make one, run the program you profiled with the trace \
             turned on:"
        ]
    ; Vdom.Node.create
        "pre"
        ~attrs:[ Vdom.Attr.class_ "empty-code" ]
        [ Vdom.Node.text
            "PROFILE_TRACE=$PWD/babel_trace.json dune exec ./my_program.exe"
        ]
    ; Vdom.Node.p
        ~attrs:[ Vdom.Attr.class_ "empty-note" ]
        [ Vdom.Node.text
            "Rerun with PROFILE_ONLY=<function> pointed at the same file to \
             re-bench one function, then drop the file again: its books \
             show this run against the last."
        ]
    ]
;;

let loaded_view (trace : Trace_data.t) (state : State.t) inject ~load_file =
  match
    Option.bind state.State.wall ~f:(fun file ->
      Trace_data.find_wall trace ~file)
    |> fun o -> Option.first_some o (List.hd trace.walls)
  with
  | None ->
    empty_state ~detail:"The trace loaded, but it holds no walls." ~load_file
  | Some wall ->
    let pages = pages_of wall in
    let n_pages = Int.max 1 (List.length pages) in
    let page = Int.clamp_exn state.page ~min:0 ~max:(n_pages - 1) in
    let page_shelves = Option.value (List.nth pages page) ~default:[] in
    let first_row_index = page * Screen_case.shelves_per_case in
    let hot =
      Option.map (Trace_data.hot_book wall) ~f:(fun b ->
        b.Trace_data.Book.id)
    in
    let set_hover h = inject (Action.Hover h) in
    let body =
      Screen_case.view
        ~trace
        ~wall
        ~page_shelves
        ~first_row_index
        ~selected:state.selected
        ~hot
        ~hover:(if Option.is_some state.lens then None else state.hover)
        ~set_hover
        ~on_open_shelf:(fun (shelf : Trace_data.Shelf.t) ->
          (* the lens zooms out of the clicked shelf's row *)
          let row_pct =
            match
              List.findi page_shelves ~f:(fun _ s ->
                String.equal
                  s.Trace_data.Shelf.function_name
                  shelf.function_name
                && s.line = shelf.line)
            with
            | Some (row, _) -> Screen_case.row_origin_pct row
            | None -> 50.
          in
          inject
            (Action.Open_lens (shelf.function_name, shelf.line, row_pct)))
        ~on_open_book:(fun id -> inject (Action.Open_book id))
        ~on_pick_wall:(fun file -> inject (Action.Pick_wall file))
    in
    let lens =
      match state.lens, lens_shelf wall state.lens with
      | None, _ | _, None -> Vdom.Node.none
      | Some (_, _, row_pct), Some shelf ->
        Screen_lens.view
          ~wall
          ~shelf
          ~row_pct
          ~selected:state.selected
          ~hot
          ~hover:state.hover
          ~set_hover
          ~on_open_book:(fun id -> inject (Action.Open_book id))
          ~on_close:(inject Action.Close_lens)
          ~dimmed:(Option.is_some state.selected)
    in
    let modal =
      (* A book can open straight from the case (no lens): fall back to
         resolving its shelf against the wall by (name, line) — the id
         carries the line so duplicate names can't open the wrong shelf. *)
      let shelf_for (id : Book_id.t) =
        match lens_shelf wall state.lens with
        | Some shelf -> Some shelf
        | None ->
          Trace_data.find_shelf_at
            wall
            ~function_name:id.function_name
            ~line:id.line
      in
      match Option.bind state.selected ~f:(fun id -> shelf_for id) with
      | None -> Vdom.Node.none
      | Some shelf ->
        (match state.selected with
         | None -> Vdom.Node.none
         | Some id ->
           Screen_book.view
             ~wall
             ~shelf
             ~id
             ~on_close:(inject Action.Close_book)
             ~on_prev:(inject (Action.Prev_book id))
             ~on_next:(inject (Action.Next_book id)))
    in
    let sheet_style =
      match state.lens, state.selected with
      | None, None -> Vdom.Attr.empty
      | _ -> Vdom.Attr.create "style" "opacity:0.26;pointer-events:none"
    in
    Vdom.Node.div
      [ Vdom.Node.div
          ~attrs:[ Vdom.Attr.class_ "sheet"; sheet_style ]
          [ header
              ~wall
              ~page
              ~n_pages
              ~search_node:(search_box ~trace ~search:state.search ~inject)
              ~inject
          ; body
          ]
      ; lens
      ; modal
      ]
;;

let view ~trace_var ~load_file (local_ graph) =
  let remote = Bonsai.Expert.Var.value trace_var in
  let state, inject =
    Bonsai.state_machine
      ~default_model:State.default
      ~apply_action:(apply_action ~trace_var)
      graph
  in
  Bonsai.map
    (Bonsai.both remote (Bonsai.both state inject))
    ~f:(fun (remote, (state, inject)) ->
      match remote with
      | Loading ->
        Vdom.Node.div
          ~attrs:[ Vdom.Attr.class_ "sheet" ]
          [ Vdom.Node.p
              ~attrs:[ Vdom.Attr.class_ "empty-note" ]
              [ Vdom.Node.text "Fetching babel_trace.json…" ]
          ]
      | Failed detail -> empty_state ~detail ~load_file
      | Loaded trace -> loaded_view trace state inject ~load_file)
;;
