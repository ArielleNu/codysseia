open Bogue
open Music_recommender
module W = Widget
module L = Layout
module P = Popup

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

(** Safe conversion from string to int option *)
let int_of_string_opt s = try Some (int_of_string s) with _ -> None

(* Helper function: Remove element at index n (0-based) from a list *)
let remove_nth n lst =
  let rec aux i = function
    | [] -> []
    | x :: xs -> if i = n then xs else x :: aux (i + 1) xs
  in
  aux 0 lst

(* Generate a random opaque color *)
let random_bg () =
  let r = Random.int 200 + 30 in
  let g = Random.int 200 + 30 in
  let b = Random.int 200 + 30 in
  L.opaque_bg (r, g, b)

(* Seed mode type *)
type seed_mode =
  | Mode_songs
  | Mode_artists
  | Mode_both

let run () =
  (* In-memory list of user seed songs/artists *)
  let seeds : string list ref = ref [] in

  (* Current mode (UI-only) *)
  let current_mode : seed_mode ref = ref Mode_artists in

  (* Title *)
  let title = W.label ~size:40 "ML Music Recommender" in

  (* Theme backgrounds *)
  let switch_bg_title = W.label ~size:16 "Switch Theme:" in

  let light_bg = L.opaque_bg (245, 245, 245) in
  let dark_bg = L.opaque_bg (100, 100, 100) in

  (* Theme mode buttons *)
  let light_mode_btn = W.button "Light" in
  let dark_mode_btn = W.button "Dark" in

  let random_color_btn = W.button "Super Secret Settings" in

  (* About button *)
  let about_btn = W.button "About" in

  let about_text =
    "ML Music Recommender\n\
     Version: 1.0\n\n\n\
    \ Authors:\n\
     - Arielle\n\
     - Ben\n\
     - Breevo\n\
     - Thomas\n\n\
    \     \n\
    \     \n\
     Cornell FA25 CS-3110 "
  in

  (* Event log *)
  let log_messages : string list ref = ref [] in
  let max_log_lines = 15 in
  (* Log clear button *)
  let clear_log_btn = W.button "Clear Log" in

  (* Seed Input *)
  let seed_input =
    W.text_input ~prompt:"Enter a song or artist, then click Add" ~size:20 ()
  in
  let add_seed_btn = W.button "Add" in
  let clear_seed_btn = W.button "Clear" in

  (* Seeds display *)
  let seeds_display = W.text_display ~w:300 ~h:280 "Current seeds:\n(Empty)" in
  (* Precise seed deletion button*)
  let delete_seed_input =
    W.text_input ~prompt:"Index to delete (1..n)" ~size:18 ()
  in
  let delete_seed_btn = W.button "Delete seed" in

  (* Event log display *)
  let log_title = W.label ~size:20 "Event log" in
  let log_display = W.text_display ~w:300 ~h:250 "(No events yet)" in

  (* CSV file input *)
  let csv_input = W.text_input ~prompt:"Dataset CSV path" ~size:20 () in
  let load_csv_btn = W.button "Load CSV" in

  (* Recommendation mode *)
  let mode_title = W.label ~size:16 "Recommendation mode:" in
  let mode_status = W.label ~size:14 "Current: Artists only" in
  let mode_songs_btn = W.button "Songs only" in
  let mode_artists_btn = W.button "Artists only" in
  let mode_both_btn = W.button "Songs + Artists" in

  (* Recommendations *)
  let recommend_btn = W.button "Recommend playlist" in
  let recs_display = W.text_display "Recommendations will appear here." in

  (* Update the seeds text display - show only last 15 seeds *)
  let refresh_seeds_display () =
    match !seeds with
    | [] -> W.set_text seeds_display "Current seeds:\n(Empty)"
    | lst ->
        let total = List.length lst in
        let max_show = 15 in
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
          if total <= max_show then "Current seeds (indexed from 1):"
          else
            Printf.sprintf
              "Current seeds (showing last %d of %d, indexed from 1):" max_show
              total
        in
        (* Indexing *)
        let start_index = total - List.length shown + 1 in
        let _, lines =
          List.fold_left
            (fun (i, acc) s ->
              let line = Printf.sprintf "%d. %s" i s in
              (i + 1, acc @ [ line ]))
            (start_index, []) shown
        in
        let body = header ^ "\n" ^ String.concat "\n" lines in
        W.set_text seeds_display body
  in
  (* Refresh log display from log_messages *)
  let refresh_log_display () =
    let header = "" in
    let body =
      match !log_messages with
      | [] -> header ^ "\n(No events yet)"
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
  (* Helper: pretty-print mode *)
  let mode_to_string = function
    | Mode_songs -> "Songs only"
    | Mode_artists -> "Artists only"
    | Mode_both -> "Songs + Artists"
  in

  (* Helper: set mode & update UI/log *)
  let set_mode m =
    current_mode := m;
    let s = mode_to_string m in
    W.set_text mode_status ("Current: " ^ s);
    log_event (Printf.sprintf "Switched seed mode to %s." s)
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

  (* Delete one seed by index*)
  W.on_click
    ~click:(fun _ ->
      let txt = String.trim (W.get_text delete_seed_input) in
      match int_of_string_opt txt with
      | None ->
          log_event
            (Printf.sprintf
               "Delete failed: \"%s\" is not a valid integer index." txt)
      | Some idx ->
          let total = List.length !seeds in
          if idx < 1 || idx > total then
            log_event
              (Printf.sprintf "Delete failed: index %d is out of range (1..%d)."
                 idx total)
          else
            let zero_based = idx - 1 in
            let old_seeds = !seeds in
            let removed =
              try List.nth old_seeds zero_based with _ -> "(unknown)"
            in
            seeds := remove_nth zero_based old_seeds;
            W.set_text delete_seed_input "";
            refresh_seeds_display ();
            log_event (Printf.sprintf "Deleted seed #%d: \"%s\"" idx removed))
    delete_seed_btn;

  (* Mode buttons *)
  W.on_click ~click:(fun _ -> set_mode Mode_songs) mode_songs_btn;

  W.on_click ~click:(fun _ -> set_mode Mode_artists) mode_artists_btn;

  W.on_click ~click:(fun _ -> set_mode Mode_both) mode_both_btn;

  (* Clear log *)
  W.on_click
    ~click:(fun _ ->
      log_messages := [];
      refresh_log_display ())
    clear_log_btn;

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
      let mode_str = mode_to_string !current_mode in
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
      log_event
        (Printf.sprintf "Generated recommendations (mode: %s)." mode_str))
    recommend_btn;

  (* ===== Layout ===== *)
  let seed_buttons_row =
    L.flat_of_w
      [ add_seed_btn; clear_seed_btn; delete_seed_btn; delete_seed_input ]
  in
  let csv_row = L.flat_of_w [ csv_input; load_csv_btn ] in
  let title_row = L.flat_of_w [ title; about_btn ] in
  let theme_row =
    L.flat_of_w [ light_mode_btn; dark_mode_btn; random_color_btn ]
  in
  let mode_row =
    L.flat_of_w [ mode_title; mode_songs_btn; mode_artists_btn; mode_both_btn ]
  in

  let left_column =
    L.tower ~margins:10 ~clip:true
      [
        title_row;
        mode_row;
        L.resident mode_status;
        L.resident seed_input;
        L.resident seeds_display;
        seed_buttons_row;
        csv_row;
      ]
  in

  let mid_column =
    L.tower ~margins:10 [ L.resident recommend_btn; L.resident recs_display ]
  in
  let right_column =
    L.tower ~margins:10
      [
        L.resident log_title;
        L.resident log_display;
        L.resident clear_log_btn;
        L.resident switch_bg_title;
        theme_row;
      ]
  in

  let main_layout =
    L.flat ~margins:15 ~background:light_bg
      [ left_column; mid_column; right_column ]
  in

  (* Light / Dark theme switching by changing main_layout background *)
  W.on_click
    ~click:(fun _ ->
      L.set_background main_layout (Some light_bg);
      log_event "Switched to Light theme.")
    light_mode_btn;

  W.on_click
    ~click:(fun _ ->
      L.set_background main_layout (Some dark_bg);
      log_event "Switched to Dark theme.")
    dark_mode_btn;

  (* Random background theme *)
  W.on_click
    ~click:(fun _ ->
      let bg = random_bg () in
      L.set_background main_layout (Some bg);
      log_event "Switched to a random background color.")
    random_color_btn;

  (* About popup: modal info box on top of main_layout *)
  W.on_click
    ~click:(fun _ ->
      Popup.info ~w:420 ~h:260 ~button:"Close" about_text main_layout)
    about_btn;

  let board = Bogue.of_layout main_layout in
  Bogue.run board

(** Main entry point *)
let () = run ()
