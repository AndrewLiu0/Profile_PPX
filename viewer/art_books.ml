open Core
open Virtual_dom

(* One drawn book, shared between the case and the shelf lens: spine rect,
   slanted top face, optional page hatch, optional head/tail bands, spine
   label rotated -90. *)

module Tone = struct
  type t =
    | Normal
    | Selected
    | Hot

  (* Leather for the open/selected book, oxblood for the hot one — steps
     validated for separation from the plain spine and from each other. *)
  let spine = function
    | Normal -> "var(--color-neutral-100)"
    | Selected -> "var(--color-accent-200)"
    | Hot -> "var(--color-accent-2-300)"
  ;;

  let top = function
    | Normal -> "var(--color-neutral-300)"
    | Selected -> "var(--color-accent-300)"
    | Hot -> "var(--color-accent-2-400)"
  ;;

  let label = function
    | Normal -> Svg.ink
    | Selected -> "var(--color-accent-800)"
    | Hot -> "var(--color-accent-2-800)"
  ;;
end

type t =
  { x : float
  ; base_y : float (* the shelf board's top: the book's bottom edge *)
  ; w : float
  ; h : float
  ; top_dx : float
  ; top_dy : float
  ; tone : Tone.t
  ; label : (string * float) option (* text and font size *)
  ; label_y_inset : float (* label baseline sits this far above base_y *)
  ; hatch : string option (* page-hatch pattern id, wide spines only *)
  ; hatch_inset : float
  ; bands : bool (* the lens's head/tail band pairs *)
  }

(* Every book gets a name if it can physically hold one: the size follows the
   spine's width down to a 6.5px whisper on the thinnest books. A name that
   doesn't fit the height at that size first shrinks (a full name in slightly
   smaller type beats a fat ellipsis), and only then ellipsizes. Only a book
   too short for three characters goes unlabeled. [y_inset] is the baseline's
   height above the book's base — the same value the caller renders with — so
   the fit leaves real headroom, not assumed headroom. *)
let spine_label ~text ~w ~h ~y_inset ~max_size =
  if Float.( < ) w 5.
  then None
  else (
    let size = Float.clamp_exn ((w *. 0.5) +. 2.5) ~min:6.5 ~max:max_size in
    let budget = h -. y_inset -. 4. in
    let fits s =
      Float.( <= ) (Float.of_int (String.length text) *. s *. 0.62) budget
    in
    let shrunk =
      budget /. (Float.of_int (max 1 (String.length text)) *. 0.62)
    in
    let size, text =
      if fits size
      then size, text
      else if Float.( >= ) shrunk (Float.max 6.5 (size *. 0.62))
      then Float.min size shrunk, text
      else (
        let max_chars = Float.to_int (budget /. (size *. 0.62)) in
        size, String.prefix text (max 1 (max_chars - 1)) ^ "…")
    in
    if Float.to_int (budget /. (size *. 0.62)) < 3
    then None
    else Some (text, size))
;;

let render ?(attrs = []) t =
  let top_y = t.base_y -. t.h in
  let top_face =
    Svg.polygon
      ~attrs:[ Svg.fill (Tone.top t.tone) ]
      [ t.x, top_y
      ; t.x +. t.w, top_y
      ; t.x +. t.w +. t.top_dx, top_y -. t.top_dy
      ; t.x +. t.top_dx, top_y -. t.top_dy
      ]
  in
  let spine =
    Svg.rect
      ~attrs:
        [ Svg.x t.x
        ; Svg.y top_y
        ; Svg.width t.w
        ; Svg.height t.h
        ; Svg.fill (Tone.spine t.tone)
        ]
      ()
  in
  let bands =
    if not t.bands
    then []
    else (
      (* A band that would strike through the title is left off: the label
         runs from its baseline up its own length, and only band lines clear
         of that run (plus breathing room) are drawn. An unlabeled spine
         keeps all four. *)
      let clear dy =
        match t.label with
        | None -> true
        | Some (text, size) ->
          let len = Float.of_int (String.length text) *. size *. 0.62 in
          let bottom = t.base_y -. t.label_y_inset +. 3. in
          Float.(dy > bottom) || Float.(dy < bottom -. len -. 6.)
      in
      let seg dy = (t.x +. 4., dy), (t.x +. t.w -. 4., dy) in
      match
        List.filter
          [ top_y +. 16.; top_y +. 23.; t.base_y -. 14.; t.base_y -. 21. ]
          ~f:clear
      with
      | [] -> []
      | ys ->
        [ Svg.path
            ~attrs:
              [ Svg.stroke Svg.ink
              ; Svg.stroke_opacity 0.45
              ; Svg.stroke_width 1.4
              ; Svg.fill Svg.none
              ]
            (Svg.strokes_d (List.map ys ~f:seg))
        ])
  in
  let hatch =
    match t.hatch with
    | Some pattern when Float.(t.w >= (2. *. t.hatch_inset) +. 12.) ->
      [ Svg.rect
          ~attrs:
            [ Svg.x (t.x +. t.hatch_inset)
            ; Svg.y top_y
            ; Svg.width (t.w -. (2. *. t.hatch_inset))
            ; Svg.height t.h
            ; Svg.fill (sprintf "url(#%s)" pattern)
            ; Svg.stroke Svg.none
            ]
          ()
      ]
    | _ -> []
  in
  let label =
    match t.label with
    | None -> []
    | Some (text, size) ->
      [ Svg.text
          ~attrs:
            [ Svg.attr
                "transform"
                (sprintf
                   "translate(%g,%g) rotate(-90)"
                   (t.x +. (t.w /. 2.) +. (size *. 0.38))
                   (t.base_y -. t.label_y_inset))
            ; Svg.font_size size
            ; Svg.fill (Tone.label t.tone)
            ; Svg.stroke Svg.none
            ]
          text
      ]
  in
  Svg.g
    ~key:(sprintf "bk-%g-%g" t.x t.base_y)
    ~attrs:(Vdom.Attr.class_ "bk" :: attrs)
    ((top_face :: spine :: bands) @ hatch @ label)
;;
