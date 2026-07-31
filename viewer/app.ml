open Core
open Bonsai_web
module Book_id = Trace_data.Book_id

(* The viewer's state and page assembly. One state machine with an action
   per concern, so a hover leaving late can never clobber a click that just
   opened a lens or a book. Navigation nests: case → shelf lens → open
   book; closing each layer returns to the one beneath. *)

module State = struct
  type t =
    { wall : string option (* None until the user picks; falls back to first *)
    ; page : int (* which case of the wall's shelves is on show *)
    ; lens : (string * int * float) option
      (* open shelf: function name, line (names can repeat), row y-percent *)
    ; selected : Book_id.t option
    ; hover : (Book_id.t * (float * float)) option
    }
  [@@deriving equal, sexp_of]

  let default = { wall = None; page = 0; lens = None; selected = None; hover = None }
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
    | Hover of (Book_id.t * (float * float)) option
  [@@deriving sexp_of]
end

type remote =
  | Loading
  | Failed of string
  | Loaded of Trace_data.t

(* "Next book" pages through the shelf the open book sits on, in the
   shelf's own thickness order, wrapping at the end. *)
let next_on_shelf (shelf : Trace_data.Shelf.t) (id : Book_id.t) =
  let books =
    Trace_data.books_of_shelf shelf
    |> List.stable_sort ~compare:(fun a b ->
      Float.compare b.Trace_data.Book.value a.Trace_data.Book.value)
    |> List.map ~f:(fun b -> b.Trace_data.Book.id)
  in
  match List.findi books ~f:(fun _ b -> Book_id.equal b id) with
  | None -> id
  | Some (i, _) -> List.nth_exn books ((i + 1) mod List.length books)
;;

(* The lens names the open shelf; resolve it against the current wall. *)
let lens_shelf (wall : Trace_data.Wall.t) = function
  | None -> None
  | Some (function_name, line, _) ->
    Trace_data.find_shelf_at wall ~function_name ~line
;;

let apply_action ~trace_var (_ctx : _ Bonsai.Apply_action_context.t) (state : State.t)
  : Action.t -> State.t
  = function
  | Pick_wall file ->
    { wall = Some file; page = 0; lens = None; selected = None; hover = None }
  | Set_page page -> { state with page; hover = None }
  | Open_lens (function_name, line, row_pct) ->
    { state with lens = Some (function_name, line, row_pct); hover = None }
  | Close_lens -> { state with lens = None; selected = None; hover = None }
  | Open_book id -> { state with selected = Some id; hover = None }
  | Close_book -> { state with selected = None }
  | Next_book id ->
    (match Bonsai.Expert.Var.get trace_var with
     | Loaded trace ->
       let shelf =
         Option.bind state.wall ~f:(fun file -> Trace_data.find_wall trace ~file)
         |> (fun o -> Option.first_some o (List.hd trace.walls))
         |> Option.bind ~f:(fun wall -> lens_shelf wall state.lens)
       in
       (match shelf with
        | Some shelf -> { state with selected = Some (next_on_shelf shelf id) }
        | None -> state)
     | Loading | Failed _ -> state)
  | Hover hover -> { state with hover }
;;

let pages_of (wall : Trace_data.Wall.t) =
  List.chunks_of wall.shelves ~length:Screen_case.shelves_per_case
;;

let header ~(wall : Trace_data.Wall.t) ~page ~n_pages ~inject =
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
            ; Vdom.Attr.create "aria-label" (if delta < 0 then "previous case" else "next case")
            ; (if enabled
               then Vdom.Attr.on_click (fun _ -> inject (Action.Set_page target))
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
    [ Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "screen-kicker" ]
        [ Vdom.Node.text "Babel Visualizer" ]
    ; Vdom.Node.h1 [ Vdom.Node.text "The Case" ]
    ; Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "screen-caption" ]
        [ Vdom.Node.text
            (sprintf
               "one wall of the room — %s, %d %s"
               wall.file
               (List.length wall.shelves)
               (if List.length wall.shelves = 1 then "shelf" else "shelves"))
        ]
    ; Vdom.Node.div ~attrs:[ Vdom.Attr.class_ "header-spacer" ] [ pager ]
    ]
;;

let empty_state ~detail =
  Vdom.Node.div
    ~attrs:[ Vdom.Attr.class_ "sheet" ]
    [ Vdom.Node.div
        ~attrs:[ Vdom.Attr.class_ "screen-kicker" ]
        [ Vdom.Node.text "Babel Visualizer" ]
    ; Vdom.Node.h1 [ Vdom.Node.text "The library is dark" ]
    ; Vdom.Node.p ~attrs:[ Vdom.Attr.class_ "empty-note" ] [ Vdom.Node.text detail ]
    ; Vdom.Node.p
        ~attrs:[ Vdom.Attr.class_ "empty-note" ]
        [ Vdom.Node.text
            "Run the program you profiled with the trace turned on, then serve the \
             file next to this page:"
        ]
    ; Vdom.Node.create
        "pre"
        ~attrs:[ Vdom.Attr.class_ "empty-code" ]
        [ Vdom.Node.text "PROFILE_TRACE=$PWD/babel_trace.json dune exec demo/demo.exe" ]
    ]
;;

let loaded_view (trace : Trace_data.t) (state : State.t) inject =
  match
    Option.bind state.State.wall ~f:(fun file -> Trace_data.find_wall trace ~file)
    |> fun o -> Option.first_some o (List.hd trace.walls)
  with
  | None -> empty_state ~detail:"The trace loaded, but it holds no walls."
  | Some wall ->
    let pages = pages_of wall in
    let n_pages = Int.max 1 (List.length pages) in
    let page = Int.clamp_exn state.page ~min:0 ~max:(n_pages - 1) in
    let page_shelves = Option.value (List.nth pages page) ~default:[] in
    let first_row_index = page * Screen_case.shelves_per_case in
    let hot = Option.map (Trace_data.hot_book wall) ~f:(fun b -> b.Trace_data.Book.id) in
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
                String.equal s.Trace_data.Shelf.function_name shelf.function_name
                && s.line = shelf.line)
            with
            | Some (row, _) -> Screen_case.row_origin_pct row
            | None -> 50.
          in
          inject (Action.Open_lens (shelf.function_name, shelf.line, row_pct)))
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
      match state.selected, lens_shelf wall state.lens with
      | None, _ | _, None -> Vdom.Node.none
      | Some id, Some shelf ->
        Screen_book.view
          ~wall
          ~shelf
          ~id
          ~on_close:(inject Action.Close_book)
          ~on_next:(inject (Action.Next_book id))
    in
    let sheet_style =
      match state.lens, state.selected with
      | None, None -> Vdom.Attr.empty
      | _ -> Vdom.Attr.create "style" "opacity:0.26;pointer-events:none"
    in
    Vdom.Node.div
      [ Vdom.Node.div
          ~attrs:[ Vdom.Attr.class_ "sheet"; sheet_style ]
          [ header ~wall ~page ~n_pages ~inject; body ]
      ; lens
      ; modal
      ]
;;

let view ~trace_var (local_ graph) =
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
    | Failed detail -> empty_state ~detail
    | Loaded trace -> loaded_view trace state inject)
;;
