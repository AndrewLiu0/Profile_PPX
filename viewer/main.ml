open Core
open Js_of_ocaml

(* Entry point: fetch babel_trace.json from next to the page, publish the
   result into a Var, and hand the app to Bonsai. The viewer starts in
   Loading and re-renders when the trace arrives. *)

let trace_var = Bonsai_web.Bonsai.Expert.Var.create App.Loading

let fetch url ~on_result =
  let xhr = XmlHttpRequest.create () in
  xhr##_open (Js.string "GET") (Js.string url) Js._true;
  xhr##.onreadystatechange
  := Js.wrap_callback (fun () ->
       if phys_equal xhr##.readyState XmlHttpRequest.DONE
       then (
         let status = xhr##.status in
         let body =
           Js.Opt.case xhr##.responseText (fun () -> "") Js.to_string
         in
         if status = 200 || status = 0 (* file:// serves status 0 *)
         then on_result (Ok body)
         else on_result (Error (sprintf "HTTP %d fetching %s" status url))));
  xhr##send Js.null
;;

let () =
  fetch "babel_trace.json" ~on_result:(fun result ->
    let remote =
      match result with
      | Error e -> App.Failed (sprintf "No trace answered the lamp (%s)." e)
      | Ok body ->
        (match Trace_data.parse body with
         | Ok trace -> App.Loaded trace
         | Error e -> App.Failed (sprintf "babel_trace.json would not parse: %s" e))
    in
    Bonsai_web.Bonsai.Expert.Var.set trace_var remote);
  Bonsai_web.Start.start (App.view ~trace_var)
;;
