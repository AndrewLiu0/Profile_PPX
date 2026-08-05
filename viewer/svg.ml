open Core
open Virtual_dom

(* Thin string-based wrappers over [Vdom.Node.create_svg]. The engraving
   style leans on presentation attributes ("fill", "stroke-opacity",
   "transform") whose values are often CSS variables or generated strings, so
   plain attributes beat the typed helpers here. *)

let node = Vdom.Node.create_svg
let attr = Vdom.Attr.create
let fattr = Vdom.Attr.create_float
let fill v = attr "fill" v
let stroke v = attr "stroke" v
let stroke_width v = fattr "stroke-width" v
let stroke_opacity v = fattr "stroke-opacity" v
let font_size v = fattr "font-size" v
let x v = fattr "x" v
let y v = fattr "y" v
let width v = fattr "width" v
let height v = fattr "height" v
let ink = "var(--color-text)"
let paper = "var(--color-bg)"
let none = "none"

let viewbox ~min_x ~min_y ~w ~h =
  attr "viewBox" (sprintf "%g %g %g %g" min_x min_y w h)
;;

let points pts =
  attr
    "points"
    (String.concat
       ~sep:" "
       (List.map pts ~f:(fun (px, py) -> sprintf "%g,%g" px py)))
;;

let polygon ?key ~attrs pts =
  node "polygon" ?key ~attrs:(points pts :: attrs) []
;;

let rect ?key ~attrs () = node "rect" ?key ~attrs []
let path ~attrs d = node "path" ~attrs:(attr "d" d :: attrs) []
let text ~attrs s = node "text" ~attrs [ Vdom.Node.text s ]
let g = node "g"
let circle ~attrs () = node "circle" ~attrs []

let line ~attrs (x1, y1) (x2, y2) =
  node
    "line"
    ~attrs:
      (fattr "x1" x1
       :: fattr "y1" y1
       :: fattr "x2" x2
       :: fattr "y2" y2
       :: attrs)
    []
;;

(* A run of straight strokes as one path: "M x y L x y M ..." *)
let strokes_d segments =
  String.concat
    (List.map segments ~f:(fun ((x1, y1), (x2, y2)) ->
       sprintf "M%.4g %.4gL%.4g %.4g" x1 y1 x2 y2))
;;

(* The vertical page-hatch pattern both bookcases use. *)
let page_pattern ~id ~cell ~stroke_w ~opacity =
  node
    "pattern"
    ~attrs:
      [ Vdom.Attr.create "id" id
      ; fattr "width" cell
      ; fattr "height" cell
      ; attr "patternUnits" "userSpaceOnUse"
      ]
    [ path
        ~attrs:[ stroke ink; stroke_opacity opacity; stroke_width stroke_w ]
        (sprintf "M0 0V%g" cell)
    ]
;;

(* Geometry *)

let lerp (ax, ay) (bx, by) t =
  ax +. ((bx -. ax) *. t), ay +. ((by -. ay) *. t)
;;

(* Deterministic jitter for the decorative art: the same (seed, i, j) must
   render the same book on every frame, so Random is off the table. A tiny
   integer hash folded to [0, 1). *)
let rand ~seed ~i ~j =
  (* constants stay under 2^27 so the literals are exact in js_of_ocaml's
     32-bit ints; wrapping multiplication is fine, it just mixes bits *)
  let h = ref (seed * 73856093) in
  let mix v = h := !h lxor (v * 19349663) * 83492791 land 0x3FFFFFFF in
  mix (i + 1);
  mix (j + 1);
  let bits = !h lxor (!h lsr 13) land 0xFFFFFF in
  Float.of_int bits /. Float.of_int 0x1000000
;;
