open Core
open Js_of_ocaml

(* Entry point and the viewer's IO. Two ways a trace gets in, one parse: an
   XHR for babel_trace.json next to the page (the serve.sh dev flow), and any
   file dropped on the page or picked with the empty state's button (the
   hosted flow — FileReader, so the trace never leaves the browser). The app
   re-renders whenever the Var changes, which is what makes re-dropping after
   a PROFILE_ONLY rerun a plain refresh. *)

let trace_var = Bonsai_web.Bonsai.Expert.Var.create App.Loading

let set_from_text body =
  let remote =
    match Trace_data.parse body with
    | Ok trace -> App.Loaded trace
    | Error e ->
      App.Failed (sprintf "babel_trace.json would not parse: %s" e)
  in
  Bonsai_web.Bonsai.Expert.Var.set trace_var remote
;;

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
         (* status 0 covers both file:// success and network-level failure;
            only a body tells them apart *)
         if status = 200 || (status = 0 && not (String.is_empty body))
         then on_result (Ok body)
         else if status = 0
         then on_result (Error (sprintf "no response fetching %s" url))
         else on_result (Error (sprintf "HTTP %d fetching %s" status url))));
  xhr##send Js.null
;;

let load_file (file : File.file Js.t) =
  let reader = new%js File.fileReader in
  reader##.onload
  := Dom.handler (fun _ ->
       (match Js.Opt.to_option (File.CoerceTo.string reader##.result) with
        | Some text -> set_from_text (Js.to_string text)
        | None -> ());
       Js._true);
  (* a directory, a permissions error: fail into the drop zone, never
     silently *)
  reader##.onerror
  := Dom.handler (fun _ ->
       Bonsai_web.Bonsai.Expert.Var.set
         trace_var
         (App.Failed "That file could not be read; try dropping it again.");
       Js._true);
  reader##readAsText file
;;

(* The whole document accepts a file drop — with a trace already on show too,
   which is the edit-compare loop's "drop the file again". Only drags that
   actually carry files are intercepted: dragging text into the search box
   keeps its default behavior. index.html installs the same guards inline so
   a drop can't navigate the tab away while the bundle is still parsing. *)
let () =
  let files_dragged (ev : Dom_html.dragEvent Js.t) =
    Js.to_array ev##.dataTransfer##.types
    |> Array.exists ~f:(fun t -> String.equal (Js.to_string t) "Files")
  in
  let doc = Dom_html.document in
  ignore
    (Dom_html.addEventListener
       doc
       Dom_html.Event.dragover
       (Dom_html.handler (fun ev ->
          if files_dragged ev
          then (
            Dom.preventDefault ev;
            Js._false)
          else Js._true))
       Js._false
     : Dom_html.event_listener_id);
  ignore
    (Dom_html.addEventListener
       doc
       Dom_html.Event.drop
       (Dom_html.handler (fun ev ->
          if files_dragged ev
          then (
            Dom.preventDefault ev;
            (match Js.Opt.to_option (ev##.dataTransfer##.files##item 0) with
             | Some file -> load_file file
             | None -> ());
            Js._false)
          else Js._true))
       Js._false
     : Dom_html.event_listener_id)
;;

let () =
  fetch "babel_trace.json" ~on_result:(fun result ->
    (* Only the Loading state listens to the XHR: a file the user already
       dropped must not be clobbered by a late (or 404) response. *)
    match Bonsai_web.Bonsai.Expert.Var.get trace_var with
    | App.Failed _ | App.Loaded _ -> ()
    | App.Loading ->
      (match result with
       | Ok body -> set_from_text body
       | Error e ->
         Bonsai_web.Bonsai.Expert.Var.set
           trace_var
           (App.Failed (sprintf "No trace answered the lamp (%s)." e))));
  Bonsai_web.Start.start
    (App.view ~trace_var ~load_file:(fun file ->
       Virtual_dom.Vdom.Effect.of_sync_fun load_file file))
;;
