open Core

(* The math, in brief:

   Each sample is one batch: y = a metric's total over [runs] calls, x =
   named predictor columns. We fit y = Xβ by ordinary least squares — β
   minimizing Σ(y − Xβ)² — via the normal equations (XᵀX)β = Xᵀy, solved by
   Gaussian elimination (k ≤ 4).

   Reading β: "one" is constantly 1, so its coefficient is the intercept —
   per-batch harness overhead, identified by the runs = 0 first batch;
   "runs"'s coefficient is the per-call cost (the number we report as
   [per_call]); any further predictor is a nuisance covariate soaking up
   noise that covaries with the response (GC pauses in a time metric).

   Choices: every model is [one + runs] plus ≤ 2 nuisances from a causal
   whitelist (GC events may explain time; nothing explains an allocation
   counter, since allocation causes collection). Constant columns are dropped
   first — collinear with "one", singular by construction. Candidates are
   scored by BIC = n·ln(RSS/n) + k·ln(n): fit reward plus ln(n) rent per
   coefficient, so a predictor must earn its residual reduction; within 2 BIC
   of the best we take the smaller model.

   Variables: y the response — one metric's per-batch totals (length n) X the
   n×k design matrix: one row per sample, one column per predictor; Xᵀ is its
   transpose x one predictor column ("one", "runs", "minor_gcs", …) β the k
   fitted coefficients, one per predictor n number of samples (batches) k
   number of predictors in the candidate model RSS residual sum of squares,
   Σ(y − Xβ)² — the fit's total squared miss BIC the model-selection score
   above; lower is better *)

type t =
  { name : string
  ; samples : Sample_structure.t array
  }

let measure ?quota ~name to_evaluate =
  let samples = Benchmark.analysis ?quota to_evaluate in
  { name; samples }
;;

let sample_count t = Array.length t.samples

(* Every sample is a row of named columns: "runs" and "nanos" live on the
   sample itself, and every other name is one of [Memprof.Stat.metrics].
   "one" is the constant predictor (always 1.), which lets an intercept be
   just another column; it is a predictor only and never appears in
   [metric_names]. All fitting and reporting below works over column names,
   so a counter added to that list needs no change in this file. *)
let column_value (s : Sample_structure.t) name =
  match name with
  | "one" -> 1.
  | "runs" -> Float.of_int s.runs
  | "nanos" -> Int63.to_float s.nanos
  | _ ->
    (match
       List.Assoc.find
         (Memprof.Stat.metrics s.memprof_stats)
         name
         ~equal:String.equal
     with
     | Some value -> value
     | None -> failwithf "Measurement: unknown metric %S" name ())
;;

(* Time first, then whatever the memory profiler reports. All samples carry
   the same metric names, so the first sample is as good as any. *)
let metric_names t =
  let memory_metrics =
    if sample_count t = 0
    then []
    else List.map (Memprof.Stat.metrics t.samples.(0).memprof_stats) ~f:fst
  in
  "nanos" :: memory_metrics
;;

module Model = struct
  (* Which columns play which role: fit
     [response = sum (coeff_i * predictor_i)]. A model is data, so growing
     the analysis means listing more names, not writing new fitting code. *)
  type nonrec t =
    { response : string
    ; predictors : string list
    }

  (* The default per-call cost model: batches of x calls cost
     [a + slope * x]. The intercept absorbs per-batch harness overhead (clock
     reads, loop setup — pinned down by the runs = 0 first batch, which times
     the harness running the thunk zero times), so the runs coefficient is
     the honest per-call cost instead of overhead smeared into a fake slope. *)
  let per_call ~response = { response; predictors = [ "one"; "runs" ] }
end

(* Each sample is a point on a scatter plot: x = a predictor column, y = the
   response column. If one call costs [slope] units, batches lie on the line
   [y = slope * x], and the least-squares best fit of that line through the
   origin is

   slope = sum (x * y) / sum (x * x)

   Per-sample overhead (clock reads, loop setup) doesn't grow with x, so it
   falls into the residuals instead of biasing the slope. This is the
   single-predictor closed form of the matrix OLS that core_bench runs;
   multi-predictor models go through [fit_opt]'s normal-equations solve
   instead. *)
let fit_through_origin t ~response ~predictor =
  let slope_numerator = ref 0. in
  let slope_denominator = ref 0. in
  Array.iter t.samples ~f:(fun s ->
    let x = column_value s predictor in
    let y = column_value s response in
    slope_numerator := !slope_numerator +. (x *. y);
    slope_denominator := !slope_denominator +. (x *. x));
  !slope_numerator, !slope_denominator
;;

(* A pivot this small relative to its column of X'X means the predictors are
   (numerically) collinear — the coefficients would be noise. *)
let relative_pivot_epsilon = 1e-12

(* General least squares: solve the normal equations (X'X) beta = X'y by
   Gaussian elimination with partial pivoting. k is tiny (<= 4), so numerical
   heroics beyond the pivoting are not worth their weight. [None] when the
   system is underdetermined (n < k) or singular. *)
let fit_opt t (model : Model.t) : (string * float) list option =
  let predictors = Array.of_list model.Model.predictors in
  let k = Array.length predictors in
  let n = Array.length t.samples in
  if n < k
  then None
  else (
    let xtx = Array.make_matrix ~dimx:k ~dimy:k 0. in
    let xty = Array.create ~len:k 0. in
    Array.iter t.samples ~f:(fun s ->
      let row = Array.map predictors ~f:(column_value s) in
      let y = column_value s model.Model.response in
      for i = 0 to k - 1 do
        xty.(i) <- xty.(i) +. (row.(i) *. y);
        for j = 0 to k - 1 do
          xtx.(i).(j) <- xtx.(i).(j) +. (row.(i) *. row.(j))
        done
      done);
    (* Column magnitudes of the untouched X'X, so the pivot test below is
       scale-free; a column that is all zeros is singular outright. *)
    let column_max =
      Array.init k ~f:(fun j ->
        Array.fold xtx ~init:0. ~f:(fun acc row ->
          Float.max acc (Float.abs row.(j))))
    in
    let exception Singular in
    match
      for col = 0 to k - 1 do
        let pivot_row = ref col in
        for row = col + 1 to k - 1 do
          if Float.( > )
               (Float.abs xtx.(row).(col))
               (Float.abs xtx.(!pivot_row).(col))
          then pivot_row := row
        done;
        if Float.( <= ) column_max.(col) 0.
           || Float.( <= )
                (Float.abs xtx.(!pivot_row).(col))
                (relative_pivot_epsilon *. column_max.(col))
        then raise Singular;
        if !pivot_row <> col
        then (
          let tmp = xtx.(col) in
          xtx.(col) <- xtx.(!pivot_row);
          xtx.(!pivot_row) <- tmp;
          let tmp = xty.(col) in
          xty.(col) <- xty.(!pivot_row);
          xty.(!pivot_row) <- tmp);
        for row = col + 1 to k - 1 do
          let factor = xtx.(row).(col) /. xtx.(col).(col) in
          for j = col to k - 1 do
            xtx.(row).(j) <- xtx.(row).(j) -. (factor *. xtx.(col).(j))
          done;
          xty.(row) <- xty.(row) -. (factor *. xty.(col))
        done
      done
    with
    | exception Singular -> None
    | () ->
      let beta = Array.create ~len:k 0. in
      for i = k - 1 downto 0 do
        let acc = ref xty.(i) in
        for j = i + 1 to k - 1 do
          acc := !acc -. (xtx.(i).(j) *. beta.(j))
        done;
        beta.(i) <- !acc /. xtx.(i).(i)
      done;
      Some
        (Array.to_list (Array.mapi predictors ~f:(fun i p -> p, beta.(i)))))
;;

let fit t (model : Model.t) : (string * float) list =
  match model.Model.predictors with
  | [ predictor ] ->
    (* The documented legacy model: through the origin, no intercept. *)
    let numerator, denominator =
      fit_through_origin t ~response:model.Model.response ~predictor
    in
    [ predictor, numerator /. denominator ]
  | _ ->
    (match fit_opt t model with
     | Some coefficients -> coefficients
     | None ->
       failwithf
         "Measurement.fit: singular or underdetermined design for response \
          %S"
         model.Model.response
         ())
;;

module Fitted_model = struct
  type nonrec t =
    { model : Model.t
    ; coefficients : (string * float) list
    ; bic : float
    }
end

let residual_sum_of_squares t ~response coefficients =
  Array.fold t.samples ~init:0. ~f:(fun acc s ->
    let predicted =
      List.fold coefficients ~init:0. ~f:(fun acc (name, coefficient) ->
        acc +. (coefficient *. column_value s name))
    in
    let residual = column_value s response -. predicted in
    acc +. (residual *. residual))
;;

(* Natural logs; [neg_infinity] on an exact fit so it beats every rival (and
   is omitted from the JSON, which cannot represent it). *)
let bic_of_rss ~n ~k rss =
  if Float.( <= ) rss 0.
  then Float.neg_infinity
  else (
    let n = Float.of_int n in
    let k = Float.of_int k in
    (n *. Float.log (rss /. n)) +. (k *. Float.log n))
;;

(* Which columns are allowed to explain a response, on causal grounds the
   data cannot supply: GC events consume time, so they may explain "nanos";
   allocation counters are what *cause* collections, so no co-response ever
   explains them. Compactions are deliberately absent — they are not recorded
   per sample. *)
let nuisance_whitelist ~response =
  match response with "nanos" -> [ "minor_gcs"; "major_gcs" ] | _ -> []
;;

(* A constant column (all-zeros included) is collinear with "one" and carries
   no information — drop it before it makes every fit singular. *)
let column_has_variance t name =
  match Array.length t.samples with
  | 0 -> false
  | _ ->
    let first = column_value t.samples.(0) name in
    Array.exists t.samples ~f:(fun s ->
      Float.( <> ) (column_value s name) first)
;;

(* Sorted by size — [], singletons, pairs — so the BIC tie rule below can
   implement "prefer the smaller model" as "prefer the earlier one". *)
let nuisance_subsets candidates =
  let singletons = List.map candidates ~f:(fun c -> [ c ]) in
  let pairs =
    List.concat_mapi candidates ~f:(fun i c ->
      List.filter_mapi candidates ~f:(fun j c' ->
        if j > i then Some [ c; c' ] else None))
  in
  ([] :: singletons) @ pairs
;;

(* The pre-intercept model, kept as the fallback when even [one + runs] is
   singular (e.g. every sample has the same batch size). Total: a degenerate
   design yields slope 0 and a NaN BIC, never an exception. *)
let legacy_fitted_model t ~response =
  let model = { Model.response; predictors = [ "runs" ] } in
  let numerator, denominator =
    fit_through_origin t ~response ~predictor:"runs"
  in
  if Float.( <= ) denominator 0.
  then { Fitted_model.model; coefficients = [ "runs", 0. ]; bic = Float.nan }
  else (
    let coefficients = [ "runs", numerator /. denominator ] in
    let rss = residual_sum_of_squares t ~response coefficients in
    { Fitted_model.model
    ; coefficients
    ; bic = bic_of_rss ~n:(Array.length t.samples) ~k:1 rss
    })
;;

(* Model selection for one response: fit [one + runs] plus every subset of <=
   2 whitelisted nuisance columns, score by BIC, and pick the smallest model
   within 2 points of the best score — attribution wants small, stable
   models, and raw RSS always votes for the biggest one. *)
let select_for_response t ~response =
  let n = sample_count t in
  let candidates =
    List.filter (nuisance_whitelist ~response) ~f:(fun name ->
      List.mem (metric_names t) name ~equal:String.equal
      && column_has_variance t name)
  in
  let fitted =
    List.filter_map (nuisance_subsets candidates) ~f:(fun subset ->
      let model =
        { Model.response; predictors = "one" :: "runs" :: subset }
      in
      let k = List.length model.Model.predictors in
      if n < k + 1
      then None
      else
        Option.map (fit_opt t model) ~f:(fun coefficients ->
          let rss = residual_sum_of_squares t ~response coefficients in
          { Fitted_model.model; coefficients; bic = bic_of_rss ~n ~k rss }))
  in
  match fitted with
  | [] -> legacy_fitted_model t ~response
  | _ :: _ ->
    let bic_min =
      List.fold fitted ~init:Float.infinity ~f:(fun acc fitted_model ->
        Float.min acc fitted_model.Fitted_model.bic)
    in
    (match
       List.find fitted ~f:(fun fitted_model ->
         Float.( <= ) fitted_model.Fitted_model.bic (bic_min +. 2.))
     with
     | Some fitted_model -> fitted_model
     | None ->
       (* Only reachable if every BIC is NaN (pathological sample data);
          [selected_models] must still not raise. *)
       legacy_fitted_model t ~response)
;;

let selected_models t =
  List.map (metric_names t) ~f:(fun name ->
    name, select_for_response t ~response:name)
;;

let coefficient (fitted_model : Fitted_model.t) name =
  match
    List.Assoc.find fitted_model.coefficients name ~equal:String.equal
  with
  | Some c -> c
  | None -> 0.
;;

let slope_per_call t ~response =
  coefficient (select_for_response t ~response) "runs"
;;

let ns_per_call t = slope_per_call t ~response:"nanos"

let per_call_slopes t =
  List.map (selected_models t) ~f:(fun (name, fitted_model) ->
    name, coefficient fitted_model "runs")
;;

(* Summary metrics are running maxima, not counters: each sample carries the
   value as of its end, and the measurement reports the largest seen. *)
let summary t =
  if sample_count t = 0
  then []
  else
    List.map
      (Memprof.Stat.summary_metrics t.samples.(0).memprof_stats)
      ~f:(fun (name, first) ->
        ( name
        , Array.fold t.samples ~init:first ~f:(fun acc s ->
            match
              List.Assoc.find
                (Memprof.Stat.summary_metrics s.memprof_stats)
                name
                ~equal:String.equal
            with
            | Some v -> Float.max acc v
            | None -> acc) ))
;;

(* Pick a readable unit for a per-call time: 1355.2 ns reads better as
   "1.36us", and 50_194_925.6 ns as "50.19ms". The unit comes from the
   magnitude so a negative value (an intercept can be) scales the same way as
   its positive twin. *)
let nanos_to_string_hum nanos =
  let magnitude = Float.abs nanos in
  if Float.( < ) magnitude 1_000.
  then sprintf "%.2fns" nanos
  else if Float.( < ) magnitude 1_000_000.
  then sprintf "%.2fus" (nanos /. 1_000.)
  else if Float.( < ) magnitude 1_000_000_000.
  then sprintf "%.2fms" (nanos /. 1_000_000.)
  else sprintf "%.2fs" (nanos /. 1_000_000_000.)
;;

(* Counts (allocations, words, GC cycles) read better with magnitude suffixes
   once they get big: 1_000_000 words as "1.00M". Suffix by magnitude, as
   above. *)
let count_to_string_hum count =
  let magnitude = Float.abs count in
  if Float.( < ) magnitude 1_000.
  then sprintf "%.2f" count
  else if Float.( < ) magnitude 1_000_000.
  then sprintf "%.2fk" (count /. 1_000.)
  else if Float.( < ) magnitude 1_000_000_000.
  then sprintf "%.2fM" (count /. 1_000_000.)
  else sprintf "%.2fG" (count /. 1_000_000_000.)
;;

(* A coefficient on "minor_gcs" is a cost per minor GC, so the unit drops the
   column name's plural "s". *)
let unit_of_predictor name =
  match String.chop_suffix name ~suffix:"s" with
  | Some unit_name -> unit_name
  | None -> name
;;

(* One line per fitted slope — time first, then the memory metrics. The
   metric name is the unit ("4.00 minor_allocs/call"). Metrics whose slope
   rounds to 0.00 are omitted: for most functions most counters are exactly
   zero, and seven lines of zeros drown the ones that matter. When the
   selected model found per-batch overhead or nuisance costs, the line
   carries those terms too: "fib: 1.36us/call + 12.40ns overhead/batch (750
   samples)". *)
let to_string_hum t =
  let line (name, fitted_model) =
    let value_to_string =
      match name with
      | "nanos" -> nanos_to_string_hum
      | _ -> count_to_string_hum
    in
    let slope = coefficient fitted_model "runs" in
    let intercept = coefficient fitted_model "one" in
    (* Signs are spliced by hand so a negative coefficient reads " - 9.47ms",
       never " + -9474396.83ns". *)
    let signed_term c = if Float.( < ) c 0. then "-" else "+" in
    let overhead =
      if Float.( < ) (Float.abs intercept) 0.005
      then ""
      else
        sprintf
          " %s %s overhead/batch"
          (signed_term intercept)
          (value_to_string (Float.abs intercept))
    in
    let nuisance_terms =
      List.filter
        fitted_model.Fitted_model.coefficients
        ~f:(fun (predictor, _) ->
          (not (String.equal predictor "one"))
          && not (String.equal predictor "runs"))
      |> List.map ~f:(fun (predictor, c) ->
        sprintf
          " (%s %s/%s)"
          (signed_term c)
          (value_to_string (Float.abs c))
          (unit_of_predictor predictor))
      |> String.concat
    in
    match name with
    | "nanos" ->
      Some
        (sprintf
           "%s: %s/call%s (%d samples)%s"
           t.name
           (nanos_to_string_hum slope)
           overhead
           (sample_count t)
           nuisance_terms)
    | _ ->
      if Float.( < ) (Float.abs slope) 0.005
      then None
      else
        Some
          (sprintf
             "%s: %s %s/call%s%s"
             t.name
             (count_to_string_hum slope)
             name
             overhead
             nuisance_terms)
  in
  String.concat
    ~sep:"\n"
    (List.filter_map (selected_models t) ~f:line
     @ List.map (summary t) ~f:(fun (name, v) ->
       sprintf "%s: %s %s" t.name (count_to_string_hum v) name))
;;

(* The two halves of the JSON export, exposed separately so [Trace] can
   assemble babel_trace.json shelves (which add file/line and rename "name"
   to "function") from the same encoding. *)
let per_call_to_yojson t : Yojson.Safe.t =
  `Assoc
    (List.map (per_call_slopes t) ~f:(fun (name, slope) ->
       name, `Float slope))
;;

(* Every metric gets an entry, even a trivial [one + runs] — the trace is
   self-documenting about which model produced each per_call slope. [bic] is
   omitted when not finite (an exact fit's -inf has no JSON spelling, and
   readers must never see one). *)
let models_to_yojson t : Yojson.Safe.t =
  `Assoc
    (List.map (selected_models t) ~f:(fun (name, fitted_model) ->
       let { Fitted_model.model = _; coefficients; bic } = fitted_model in
       let fields =
         [ ( "predictors"
           , `List
               (List.map coefficients ~f:(fun (predictor, _) ->
                  `String predictor)) )
         ; ( "coefficients"
           , `List (List.map coefficients ~f:(fun (_, c) -> `Float c)) )
         ]
       in
       let fields =
         if Float.is_finite bic
         then fields @ [ "bic", `Float bic ]
         else fields
       in
       name, `Assoc fields))
;;

let samples_to_yojson t : Yojson.Safe.t =
  let names = metric_names t in
  let sample_to_json (s : Sample_structure.t) =
    `Assoc
      (("runs", `Int s.runs)
       :: List.map names ~f:(fun name -> name, `Float (column_value s name))
      )
  in
  `List (Array.to_list (Array.map t.samples ~f:sample_to_json))
;;

let summary_to_yojson t : Yojson.Safe.t =
  `Assoc (List.map (summary t) ~f:(fun (name, v) -> name, `Float v))
;;

let to_yojson t : Yojson.Safe.t =
  `Assoc
    [ "name", `String t.name
    ; "per_call", per_call_to_yojson t
    ; "models", models_to_yojson t
    ; "summary", summary_to_yojson t
    ; "samples", samples_to_yojson t
    ]
;;

let save_json t ~filename = Yojson.Safe.to_file filename (to_yojson t)

module For_testing = struct
  let measurement ~name rows =
    let samples =
      Array.of_list_map rows ~f:(fun (runs, nanos, minor_gcs) ->
        let s = Sample_structure.create () in
        s.runs <- runs;
        s.nanos <- Int63.of_int nanos;
        s.memprof_stats
        <- { (Memprof.Stat.zero ()) with
             gc =
               { Memprof.Stat.Gc_counters.peak_major_heap_words = 0
               ; minor_collections = minor_gcs
               ; major_collections = 0
               }
           };
        s)
    in
    { name; samples }
  ;;
end
