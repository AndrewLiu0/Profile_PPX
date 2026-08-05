open Core
open Virtual_dom

(* The hexagonal room — Borges' library drawn as an axonometric engraving.
   One room is one level of the call tree; each shelved wall is a source
   file. Geometry follows the design handoff: hexagon floor with y-scale
   0.55, wall faces splayed outward from their floor edge by k = 1.5 rising h
   = 170, an open hexagonal well repeating downward in shrinking rings,
   stairs leaving through the two near corners, arrows pointing outward.

   Everything is derived from the center (480, 300) and radius 210 of the
   mock, so the whole figure scales with the enclosing <svg>'s width. *)

let cx = 480.
let cy = 300.
let r_outer = 210.

(* y-scale 0.55 applied to the hexagon's vertical extent *)
let ky = 0.55 *. Float.sin (Float.pi /. 3.)

(* Pointy-east hexagon vertices at radius r: E SE SW W NW NE *)
let hex r =
  let dy = r *. ky in
  [ cx +. r, cy (* E *)
  ; cx +. (r /. 2.), cy +. dy (* SE *)
  ; cx -. (r /. 2.), cy +. dy (* SW *)
  ; cx -. r, cy (* W *)
  ; cx -. (r /. 2.), cy -. dy (* NW *)
  ; cx +. (r /. 2.), cy -. dy (* NE *)
  ]
;;

let nth pts i = List.nth_exn pts (i mod 6)

let unit_from_center (px, py) =
  let dx, dy = px -. cx, py -. cy in
  let len = Float.hypot dx dy in
  dx /. len, dy /. len
;;

let add (ax, ay) (bx, by) = ax +. bx, ay +. by
let scale (ax, ay) s = ax *. s, ay *. s
let sub (ax, ay) (bx, by) = ax -. bx, ay -. by

(* Overshoot a stroke a few units past both ends — the hand-drawn feel. *)
let overshoot p q by =
  let d = sub q p in
  let len = Float.hypot (fst d) (snd d) in
  let d = scale d (1. /. len) in
  sub p (scale d by), add q (scale d by)
;;

let floor_hex = hex r_outer
let well_hex = hex 110.

(* A wall's floor edge is [c1 → c2]; its top edge splays those corners
   outward by 1.5 from the center and rises 170. P (u, v) spans the face: u
   along the wall, v from floor (0) to top (1). *)
module Wall_face = struct
  type t =
    { f1 : float * float
    ; f2 : float * float
    ; t1 : float * float
    ; t2 : float * float
    }

  let make c1 c2 =
    let splay (px, py) =
      cx +. ((px -. cx) *. 1.5), cy +. ((py -. cy) *. 1.5) -. 170.
    in
    { f1 = c1; f2 = c2; t1 = splay c1; t2 = splay c2 }
  ;;

  let p t ~u ~v = Svg.lerp (Svg.lerp t.f1 t.t1 v) (Svg.lerp t.f2 t.t2 v) u
end

let solid = Svg.fill Svg.ink

let wall_contour_attrs =
  [ Svg.stroke Svg.ink
  ; Svg.stroke_width 2.4
  ; Svg.fill Svg.none
  ; Svg.attr "stroke-linecap" "round"
  ]
;;

(* Impressionistic books: one stroke per spine, ragged heights, a few
   leaning, every ~7th drawn bold — plus the shelf boards as thin solid
   quads. [seed] keeps the jitter stable across renders. *)
let shelved_wall_face ~seed ~boards ~tinted ~face =
  let open Wall_face in
  let face_poly =
    Svg.polygon
      ~attrs:
        [ Svg.fill (if tinted then "var(--color-accent-100)" else Svg.paper)
        ; Svg.stroke Svg.ink
        ; Svg.stroke_width 1.
        ; Svg.stroke_opacity 0.55
        ]
      [ face.f1; face.f2; face.t2; face.t1 ]
  in
  let nb = boards in
  let v_of i = Float.of_int i /. Float.of_int (nb + 1) in
  let board_quads =
    List.map
      (List.range 1 (nb + 1))
      ~f:(fun i ->
        let v = v_of i in
        let a = p face ~u:0. ~v
        and b = p face ~u:1. ~v in
        let drop = 0.0141 in
        let a' = p face ~u:0.004 ~v:(v -. drop)
        and b' = p face ~u:0.997 ~v:(v -. drop) in
        Svg.polygon ~attrs:[ solid; Svg.stroke Svg.none ] [ a; b; b'; a' ])
  in
  let edge_len =
    Float.hypot (fst (sub face.f2 face.f1)) (snd (sub face.f2 face.f1))
  in
  let band_strokes =
    List.concat_map
      (List.range 0 (nb + 1))
      ~f:(fun band ->
        let v_lo = v_of band +. 0.04 in
        let v_hi = v_of (band + 1) -. 0.062 in
        let n = Int.max 8 (Float.to_int (edge_len /. 5.4)) in
        List.filter_map (List.range 0 n) ~f:(fun j ->
          let r k = Svg.rand ~seed ~i:((band * 977) + k) ~j in
          if Float.(r 5 < 0.06)
          then None (* the odd missing book *)
          else (
            let u =
              (Float.of_int j +. 0.2 +. (r 0 *. 0.6)) /. Float.of_int n
            in
            let height = 0.7 +. (r 1 *. 0.3) in
            let lean =
              if Float.(r 2 < 0.12) then (r 3 -. 0.5) *. 0.024 else 0.
            in
            let bottom = p face ~u ~v:v_lo in
            let top =
              p face ~u:(u +. lean) ~v:(v_lo +. ((v_hi -. v_lo) *. height))
            in
            Some ((bottom, top), Float.(r 4 < 0.1)))))
  in
  let plain =
    List.filter_map band_strokes ~f:(fun (s, bold) ->
      Option.some_if (not bold) s)
  and bold =
    List.filter_map band_strokes ~f:(fun (s, bold) -> Option.some_if bold s)
  in
  let strokes_path ~w segs =
    Svg.path
      ~attrs:
        [ Svg.stroke Svg.ink
        ; Svg.stroke_width w
        ; Svg.stroke_opacity 0.9
        ; Svg.fill Svg.none
        ]
      (Svg.strokes_d segs)
  in
  let contour =
    let a, b = overshoot face.f1 face.f2 4. in
    let c, d = overshoot face.f2 face.t2 4. in
    let e, f = overshoot face.t2 face.t1 4. in
    let g', h = overshoot face.t1 face.f1 4. in
    Svg.path
      ~attrs:wall_contour_attrs
      (Svg.strokes_d [ a, b; c, d; e, f; g', h ])
  in
  let wedge corner_floor corner_top =
    let d = unit_from_center corner_floor in
    let off = scale d 14. in
    Svg.polygon
      ~attrs:[ solid; Svg.stroke Svg.ink; Svg.stroke_width 1. ]
      [ corner_floor; corner_top; add corner_top off; add corner_floor off ]
  in
  [ face_poly; strokes_path ~w:1. plain; strokes_path ~w:2.6 bold ]
  @ board_quads
  @ [ contour; wedge face.f1 face.t1; wedge face.f2 face.t2 ]
;;

(* The open well: rings shrinking and dropping toward the center, far faces
   of the first drop solid ink, later drops book-hatched galleries. *)
let well ~clip_id =
  let rings =
    [ 110., 0.; 85., 13.; 66., 23.; 51., 31.; 39., 37.; 30., 42. ]
  in
  let ring_hex (r, dy) =
    List.map (hex r) ~f:(fun (px, py) -> px, py +. dy)
  in
  let clip =
    Vdom.Node.create_svg
      "clipPath"
      ~attrs:[ Svg.attr "id" clip_id ]
      [ Svg.polygon ~attrs:[] well_hex ]
  in
  (* Far faces connect vertices W-NW, NW-NE, NE-E of consecutive rings. *)
  let far_faces outer inner ~first =
    List.concat_map
      [ 3, 4; 4, 5; 5, 0 ]
      ~f:(fun (i, j) ->
        let a1 = nth outer i
        and a2 = nth outer j
        and b1 = nth inner i
        and b2 = nth inner j in
        if first
        then
          [ Svg.polygon
              ~attrs:[ solid; Svg.stroke Svg.none ]
              [ a1; a2; b2; b1 ]
          ]
        else (
          let quad =
            Svg.polygon
              ~attrs:[ Svg.fill Svg.paper; Svg.stroke Svg.none ]
              [ a1; a2; b2; b1 ]
          in
          let n = 22 in
          let hatch =
            List.map (List.range 0 n) ~f:(fun k ->
              let t = (Float.of_int k +. 0.7) /. Float.of_int n in
              Svg.lerp a1 a2 t, Svg.lerp b1 b2 t)
          in
          let hatch_path =
            Svg.path
              ~attrs:
                [ Svg.stroke Svg.ink
                ; Svg.stroke_width 0.9
                ; Svg.stroke_opacity 0.9
                ; Svg.fill Svg.none
                ]
              (Svg.strokes_d hatch)
          in
          let shelf_line =
            Svg.line
              ~attrs:[ Svg.stroke Svg.ink; Svg.stroke_width 1.1 ]
              (Svg.lerp a1 b1 0.5)
              (Svg.lerp a2 b2 0.5)
          in
          [ quad; hatch_path; shelf_line ]))
  in
  let ring_outline pts =
    Svg.polygon
      ~attrs:
        [ Svg.fill Svg.none
        ; Svg.stroke Svg.ink
        ; Svg.stroke_width 1.4
        ; Svg.stroke_opacity 0.9
        ]
      pts
  in
  let drops =
    List.mapi
      (List.zip_exn (List.drop_last_exn rings) (List.tl_exn rings))
      ~f:(fun i (outer, inner) ->
        far_faces (ring_hex outer) (ring_hex inner) ~first:(i = 0)
        @ [ ring_outline (ring_hex inner) ])
    |> List.concat
  in
  let rim_contour =
    (* heavy segmented rim around the well mouth *)
    let segs =
      List.map (List.range 0 6) ~f:(fun i ->
        overshoot (nth well_hex i) (nth well_hex (i + 1)) 3.)
    in
    Svg.path
      ~attrs:
        [ Svg.stroke Svg.ink
        ; Svg.stroke_width 2.2
        ; Svg.fill Svg.none
        ; Svg.attr "stroke-linecap" "round"
        ]
      (Svg.strokes_d segs)
  in
  [ clip
  ; Svg.g ~attrs:[ Svg.attr "clip-path" (sprintf "url(#%s)" clip_id) ] drops
  ; rim_contour
  ]
;;

let floor_ring =
  let base =
    Svg.polygon
      ~attrs:
        [ Svg.fill Svg.paper
        ; Svg.stroke Svg.ink
        ; Svg.stroke_width 1.2
        ; Svg.stroke_opacity 0.5
        ]
      floor_hex
  in
  (* visible slab depth on the three near edges (E-SE, SE-SW, SW-W) *)
  let slabs =
    List.map
      [ 0, 1; 1, 2; 2, 3 ]
      ~f:(fun (i, j) ->
        let a = nth floor_hex i
        and b = nth floor_hex j in
        Svg.polygon
          ~attrs:
            [ Svg.fill Svg.paper
            ; Svg.stroke Svg.ink
            ; Svg.stroke_width 1.4
            ; Svg.stroke_opacity 0.9
            ]
          [ a; b; add b (0., 14.); add a (0., 14.) ])
  in
  let near_contour =
    let segs =
      List.map
        [ 0, 1; 1, 2; 2, 3 ]
        ~f:(fun (i, j) -> overshoot (nth floor_hex i) (nth floor_hex j) 4.)
    in
    Svg.path
      ~attrs:
        [ Svg.stroke Svg.ink
        ; Svg.stroke_width 2.6
        ; Svg.fill Svg.none
        ; Svg.attr "stroke-linecap" "round"
        ]
      (Svg.strokes_d segs)
  in
  (base :: slabs) @ [ near_contour ]
;;

(* The front wall is cut for the view: a solid band along the bottom edge. *)
let front_cut_band =
  let sw = nth floor_hex 2
  and se = nth floor_hex 1 in
  Svg.polygon
    ~attrs:[ solid; Svg.stroke Svg.ink; Svg.stroke_width 1. ]
    [ add se (0., 14.)
    ; add sw (0., 14.)
    ; add sw (0., 36.)
    ; add se (0., 36.)
    ]
;;

(* A ruled stair ramp leaving a near corner, ending in a black landing. *)
let stair ~edge_i ~edge_j =
  let a = nth floor_hex edge_i
  and b = nth floor_hex edge_j in
  let p1 = Svg.lerp a b 0.18
  and p2 = Svg.lerp a b 0.52 in
  let edge_dir = sub b a in
  let len = Float.hypot (fst edge_dir) (snd edge_dir) in
  let normal = scale (snd edge_dir /. len, -.(fst edge_dir /. len)) 116. in
  let q1 = add p1 normal
  and q2 = add p2 normal in
  let ramp =
    Svg.polygon
      ~attrs:[ Svg.fill Svg.paper; Svg.stroke Svg.none ]
      [ p1; p2; q2; q1 ]
  in
  let rungs =
    List.map (List.range 1 11) ~f:(fun k ->
      let t = Float.of_int k /. 11. in
      Svg.lerp p1 q1 t, Svg.lerp p2 q2 t)
  in
  let rungs_path =
    Svg.path
      ~attrs:
        [ Svg.stroke Svg.ink
        ; Svg.stroke_width 1.
        ; Svg.stroke_opacity 0.9
        ; Svg.fill Svg.none
        ]
      (Svg.strokes_d rungs)
  in
  let contour =
    let s1 = overshoot p1 p2 3.
    and s2 = overshoot p2 q2 3.
    and s3 = overshoot q2 q1 3.
    and s4 = overshoot q1 p1 3. in
    Svg.path
      ~attrs:
        [ Svg.stroke Svg.ink
        ; Svg.stroke_width 2.2
        ; Svg.fill Svg.none
        ; Svg.attr "stroke-linecap" "round"
        ]
      (Svg.strokes_d [ s1; s2; s3; s4 ])
  in
  let landing =
    Svg.polygon
      ~attrs:[ solid; Svg.stroke Svg.none ]
      [ q2; q1; add q1 (5., 15.); add q2 (5., 15.) ]
  in
  [ ramp; rungs_path; contour; landing ]
;;

(* Solid arrowhead with a white dot: the library continues outward. *)
let arrow center dir =
  let d = dir in
  let perp = -.snd d, fst d in
  let tip = add center (scale d 18.) in
  let base = sub center (scale d 12.) in
  [ Svg.polygon
      ~attrs:[ solid; Svg.stroke Svg.none ]
      [ tip; add base (scale perp 16.); sub base (scale perp 16.) ]
  ; Svg.circle
      ~attrs:
        [ Svg.fattr "cx" (fst center)
        ; Svg.fattr "cy" (snd center)
        ; Svg.fattr "r" 4.2
        ; Svg.fill Svg.paper
        ]
      ()
  ]
;;

let top_arrows =
  let top_arrow floor_corner =
    let face = Wall_face.make floor_corner floor_corner in
    let d = unit_from_center floor_corner in
    arrow (add face.Wall_face.t1 (scale d 13.)) d
  in
  List.concat_map [ 3; 4; 5; 0 ] ~f:(fun i -> top_arrow (nth floor_hex i))
;;

(* The near-corner arrows belong to the passages, so they are built per
   corner and grouped with their stair and caption below. *)
let bottom_arrow i =
  let corner = nth floor_hex i in
  let d = unit_from_center corner in
  arrow (add corner (scale d 48.)) d
;;

(* ——— Assembly ——— *)

(* The four shelved wall slots, in the order files are assigned to them:
   back, upper-left, upper-right, front (the front one is the cut band, so it
   gets a label but no drawn shelves). *)
type slot =
  | Back
  | Left
  | Right
  | Front

let slots = [ Back; Left; Right; Front ]

let label_spot = function
  | Back -> (cx, -84.), "middle"
  | Left -> (250., -52.), "end"
  | Right -> (712., -52.), "start"
  | Front -> (cx, 482.), "middle"
;;

(* Four wall slots make one room; more files continue into further rooms,
   reached through the passages. [current]'s room is the one on show, its
   wall tinted with the leather accent. Walls, labels and passages all
   navigate via [on_pick]. *)
let walls_per_room = 4

let figure ~files ~current ~on_pick =
  let rooms = List.chunks_of files ~length:walls_per_room in
  let n_rooms = List.length rooms in
  let room_index =
    match
      List.findi rooms ~f:(fun _ fs ->
        List.mem fs current ~equal:String.equal)
    with
    | Some (i, _) -> i
    | None -> 0
  in
  let room_files = Option.value (List.nth rooms room_index) ~default:[] in
  let slot_assignment =
    List.zip_exn (List.take slots (List.length room_files)) room_files
  in
  let file_of_slot slot =
    List.Assoc.find slot_assignment ~equal:Poly.equal slot
  in
  let is_current slot =
    match file_of_slot slot with
    | Some f -> String.equal f current
    | None -> false
  in
  let wall_of_slot = function
    | Back ->
      Some (Wall_face.make (nth floor_hex 4) (nth floor_hex 5), 5, 101)
    | Left ->
      Some (Wall_face.make (nth floor_hex 3) (nth floor_hex 4), 4, 211)
    | Right ->
      Some (Wall_face.make (nth floor_hex 5) (nth floor_hex 0), 4, 307)
    | Front -> None
  in
  let walls =
    List.concat_map [ Back; Left; Right ] ~f:(fun slot ->
      match wall_of_slot slot with
      | None -> []
      | Some (face, boards, seed) ->
        let nodes =
          shelved_wall_face ~seed ~boards ~tinted:(is_current slot) ~face
        in
        (* a wall with a file behind it is a door into that case *)
        (match file_of_slot slot with
         | None -> nodes
         | Some file ->
           [ Svg.g
               ~attrs:
                 [ Svg.attr "cursor" "pointer"
                 ; Vdom.Attr.on_click (fun _ -> on_pick file)
                 ]
               nodes
           ]))
  in
  let labels =
    List.concat_map slots ~f:(fun slot ->
      match file_of_slot slot with
      | None -> []
      | Some file ->
        let (lx, ly), anchor = label_spot slot in
        [ Svg.text
            ~attrs:
              [ Svg.x lx
              ; Svg.y ly
              ; Svg.font_size 27.
              ; Svg.attr "text-anchor" anchor
              ; Svg.fill
                  (if is_current slot
                   then "var(--color-accent-800)"
                   else "var(--color-neutral-800)")
              ; Svg.attr "cursor" "pointer"
              ; Vdom.Attr.on_click (fun _ -> on_pick file)
              ]
            file
        ])
  in
  (* The two passages — stair, outward arrow and caption as one piece — walk
     the rooms in a cycle when the library holds more than one room: right to
     the next, left to the previous. A lone room keeps them as the
     engraving's decoration. *)
  let passages =
    let passage ~edge_i ~edge_j ~corner ~lx ~anchor ~delta =
      let target =
        if n_rooms < 2
        then None
        else
          List.nth rooms ((room_index + delta + n_rooms) mod n_rooms)
          |> Option.bind ~f:List.hd
      in
      let label =
        Svg.text
          ~attrs:
            [ Svg.x lx
            ; Svg.y 478.
            ; Svg.font_size 24.
            ; Svg.attr "font-style" "italic"
            ; Svg.attr "text-anchor" anchor
            ; Svg.fill
                (match target with
                 | Some _ -> "var(--color-accent-800)"
                 | None -> "var(--color-neutral-600)")
            ]
          "passage"
      in
      let nodes = stair ~edge_i ~edge_j @ bottom_arrow corner @ [ label ] in
      match target with
      | None -> nodes
      | Some file ->
        [ Svg.g
            ~attrs:
              [ Svg.attr "cursor" "pointer"
              ; Vdom.Attr.on_click (fun _ -> on_pick file)
              ]
            nodes
        ]
    in
    passage ~edge_i:0 ~edge_j:1 ~corner:1 ~lx:790. ~anchor:"start" ~delta:1
    @ passage
        ~edge_i:2
        ~edge_j:3
        ~corner:2
        ~lx:180.
        ~anchor:"end"
        ~delta:(-1)
  in
  Svg.node
    "svg"
    ~attrs:
      [ Svg.viewbox ~min_x:(-10.) ~min_y:(-112.) ~w:980. ~h:616.
      ; Svg.attr "width" "100%"
      ; Svg.attr "style" "display:block"
      ; Svg.attr "role" "img"
      ; Svg.attr
          "aria-label"
          "The hexagonal room: shelved walls around the open well, stairs \
           leaving through two passages, the hexagon repeating below"
      ]
    (floor_ring
     @ well ~clip_id:"wellmini"
     @ walls
     @ [ (match file_of_slot Front with
          | None -> front_cut_band
          | Some file ->
            Svg.g
              ~attrs:
                [ Svg.attr "cursor" "pointer"
                ; Vdom.Attr.on_click (fun _ -> on_pick file)
                ]
              [ front_cut_band ])
       ]
     @ top_arrows
     @ labels
     @ passages)
;;
