open Bogue
open Music_recommender
module W = Widget
module L = Layout

(* ========= Backend ========= *)

module Backend = struct
  let dataset_ref : Dataset.t option ref = ref None
  let model_ref : Classifier.t option ref = ref None

  (* Assume the trained model is saved as "model.bin" in the root level *)
  let default_model_path = "model.bin"

  let load_csv (path : string) : string =
    try
      let songs = Data_loader.load_songs path in
      let song_count = List.length songs in
      let ds = Dataset.of_songs songs in
      dataset_ref := Some ds;

      (* Try to load the model at the same time *)
      let model_result =
        try
          let m = Classifier.load default_model_path in
          model_ref := Some m;
          Printf.sprintf " and loaded model '%s'." default_model_path
        with _ ->
          model_ref := None;
          Printf.sprintf
            ". WARNING: could not load model '%s' (run training first)."
            default_model_path
      in
      Printf.sprintf "Loaded %d songs from '%s'%s" song_count path model_result
    with
    | Data_loader.Load_error msg -> Printf.sprintf "Error loading CSV: %s" msg
    | exn ->
        Printf.sprintf "Unexpected error loading CSV: %s"
          (Printexc.to_string exn)

  let recommend (seeds : string list) : (string * string) list =
    match (!dataset_ref, !model_ref) with
    | None, _ -> [ ("Load a CSV dataset first.", "") ]
    | _, None ->
        [
          ( "Model not loaded. Make sure 'model.bin' exists in the project root.",
            "" );
        ]
    | Some ds, Some model -> (
        match seeds with
        | [] -> [ ("Add some favorite songs/artists first.", "") ]
        | _ ->
            let recs =
              Recommender.recommend_by_artists ~model ~dataset:ds ~artists:seeds
                ~limit:20
            in
            List.map (fun s -> (Song.title s, Song.artist s)) recs)
end

(* ========= UI ========= *)

(** Global UI Scaling *)
let () = Theme.set_scale 2.0

let run () =
  (* In-memory list of user seed songs/artists *)
  let seeds : string list ref = ref [] in

  (* Title *)
  let title = W.label ~size:40 "ML Music Recommender" in

  (* Event log *)
  let log_messages : string list ref = ref [] in
  let max_log_lines = 10 in

  (* Seed Input *)
  let seed_input =
    W.text_input ~prompt:"Enter a song or artist, then click Add" ~size:20 ()
  in
  let add_seed_btn = W.button "Add" in
  let clear_seed_btn = W.button "Clear" in

  (* Seeds display *)
  let seeds_display = W.text_display "Current seeds:\n(Empty)" in
  let seeds_layout = L.resident seeds_display in
  (* Make the seeds display scrollable *)
  let seeds_scroll =
    L.make_clip ~h:120 ~scrollbar:true ~scrollbar_inside:true
      ~scrollbar_width:10 seeds_layout
  in

  (* Event log display *)
  let log_title = W.label ~size:20 "Event log" in
  let log_display = W.text_display "Event log:\n(no events yet)" in
  let log_layout = L.resident log_display in
  let log_scroll =
    L.make_clip ~h:100 ~scrollbar:true ~scrollbar_inside:true
      ~scrollbar_width:10 log_layout
  in

  (* CSV file input *)
  let csv_input = W.text_input ~prompt:"Dataset CSV path" ~size:20 () in
  let load_csv_btn = W.button "Load CSV" in

  (* Recommendations *)
  let recommend_btn = W.button "Recommend playlist" in
  let recs_display = W.text_display "Recommendations will appear here." in

  (* Update the seeds text display - show only last 7 seeds *)
  let refresh_seeds_display () =
    match !seeds with
    | [] -> W.set_text seeds_display "Current seeds:\n(Empty)"
    | lst ->
        let total = List.length lst in
        let max_show = 7 in
        let shown =
          if total <= max_show then lst
          else
            let rec drop n l =
              if n <= 0 then l
              else
                match l with
                | [] -> []
                | _ :: t -> drop (n - 1) t
            in
            drop (total - max_show) lst
        in
        let header =
          if total <= max_show then "Current seeds:"
          else
            Printf.sprintf "Current seeds (showing last %d of %d):" max_show
              total
        in
        let lines = List.map (fun s -> "- " ^ s) shown in
        let body = header ^ "\n" ^ String.concat "\n" lines in
        W.set_text seeds_display body
  in
  (* Refresh log display from log_messages *)
  let refresh_log_display () =
    let header = "Event log:" in
    let body =
      match !log_messages with
      | [] -> header ^ "\n(no events yet)"
      | lines -> header ^ "\n" ^ String.concat "\n" lines
    in
    W.set_text log_display body
  in

  (* Append a new log line *)
  let log_event (msg : string) =
    let tm = Unix.localtime (Unix.time ()) in
    let timestamp =
      Printf.sprintf "%02d:%02d:%02d" tm.Unix.tm_hour tm.Unix.tm_min
        tm.Unix.tm_sec
    in
    let entry = Printf.sprintf "[%s] %s" timestamp msg in
    let existing = !log_messages in
    let trimmed =
      if List.length existing >= max_log_lines then
        match List.rev existing with
        | [] -> []
        | _last :: rev_tail -> List.rev rev_tail
      else existing
    in
    log_messages := entry :: trimmed;
    refresh_log_display ()
  in

  (* ===== Event bindings ===== *)

  (* Add seed *)
  W.on_click
    ~click:(fun _ ->
      let v = String.trim (W.get_text seed_input) in
      if v <> "" then begin
        seeds := !seeds @ [ v ];
        W.set_text seed_input "";
        refresh_seeds_display ();
        log_event (Printf.sprintf "Added seed: \"%s\"" v)
      end
      else log_event "Tried to add an empty seed (ignored).")
    add_seed_btn;

  (* Clear seeds *)
  W.on_click
    ~click:(fun _ ->
      seeds := [];
      refresh_seeds_display ();
      W.set_text recs_display "Recommendations will appear here.";
      log_event "Cleared all seeds.")
    clear_seed_btn;

  (* Load CSV *)
  W.on_click
    ~click:(fun _ ->
      let path = String.trim (W.get_text csv_input) in
      if path <> "" then begin
        let msg = Backend.load_csv path in
        W.set_text recs_display msg;
        log_event (Printf.sprintf "Loaded CSV: %s" path)
      end
      else log_event "CSV path empty: nothing loaded.")
    load_csv_btn;

  (* Generate recommendations *)
  W.on_click
    ~click:(fun _ ->
      let recs = Backend.recommend !seeds in
      let lines =
        match recs with
        | [] -> "No recommendations."
        | _ ->
            "Recommended playlist:\n"
            ^ String.concat "\n"
                (List.map
                   (fun (song, artist) ->
                     if artist = "" then song else "- " ^ song ^ " — " ^ artist)
                   recs)
      in
      W.set_text recs_display lines;
      log_event "Generated recommendations.")
    recommend_btn;

  (* ===== Layout ===== *)
  let left_column =
    L.tower ~margins:10 ~clip:true
      [
        L.resident title;
        L.resident seed_input;
        seeds_scroll;
        L.flat_of_w [ add_seed_btn; clear_seed_btn ];
        L.flat_of_w [ csv_input; load_csv_btn ];
      ]
  in

  let mid_column =
    L.tower ~margins:10 [ L.resident recommend_btn; L.resident recs_display ]
  in
  let right_column = L.tower ~margins:10 [ L.resident log_title; log_scroll ] in

  let main_layout =
    L.flat ~margins:15 [ left_column; mid_column; right_column ]
  in

  let board = Bogue.of_layout main_layout in
  Bogue.run board

(** Main entry point *)
let () = run ()
