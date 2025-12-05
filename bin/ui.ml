(** Graphical user interface for the music recommender application. This module
    contains the Bogue-based splash screen and main dashboard that let the user
    load a dataset, pick seeds, and request playlists. *)

open Bogue
open Music_recommender
module W = Widget
module L = Layout

(* Define the seed_mode type globally in the file *)

type seed_mode =
  | Mode_songs
  | Mode_artists
  | Mode_both

(* ========= Backend ========= *)

(** [Backend] stores the currently loaded dataset and classifier model in
    mutable references, which the UI callbacks consult when the user clicks
    buttons.

    AF:
    - [dataset_ref] represents the dataset currently loaded from a CSV file, or
      [None] if the user has not loaded any dataset yet.
    - [model_ref] represents the trained classifier model associated with the
      currently loaded dataset, or [None] if no model could be loaded.

    RI:
    - If [model_ref] is [Some m], then [dataset_ref] must be [Some ds] and the
      feature dimension of [ds] must match what [m] expects.
    - [dataset_ref] and [model_ref] are updated only by the functions in this
      module after successfully loading a dataset and/or model.
    - The file path stored in [default_model_path] is always relative, never
      absolute. *)
module Backend = struct
  (** The currently loaded dataset, if any. *)
  let dataset_ref : Dataset.t option ref = ref None

  (** The currently loaded classifier model, if any. *)
  let model_ref : Classifier.t option ref = ref None

  (** Default file path for the serialized model. *)
  let default_model_path = "model.bin"

  (** [load_csv path] attempts to load a dataset from [path] and also tries to
      load the default model from [default_model_path]. It returns a status
      message for display in the UI.

      On success, [dataset_ref] is [Some ds] where [ds] was loaded from [path].
      If loading [default_model_path] succeeds, then [model_ref] is [Some m];
      otherwise [model_ref] is [None] and the returned message contains a
      warning. *)
  let load_csv (path : string) : string =
    try
      let songs = Data_loader.load_songs path in
      let song_count = List.length songs in
      let ds = Dataset.of_songs songs in
      dataset_ref := Some ds;

      (* Try to load the model at the same time. *)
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

  (** [recommend seeds] uses the currently loaded dataset and model to produce a
      list of [(song_title, artist)] recommendations based on [seeds]. If there
      is no dataset or no model, it returns a singleton list containing an
      informative message instead. *)
  let recommend (mode : seed_mode) (seeds : string list) :
      (string * string) list =
    match (!dataset_ref, !model_ref) with
    | None, _ -> [ ("Load a CSV dataset first.", "") ]
    | _, None ->
        [
          ( "Model not loaded. Make sure 'model.bin' exists in the project root.",
            "" );
        ]
    | Some ds, Some model -> (
        match mode with
        | Mode_songs ->
            (* Handle song-based recommendations *)
            let recs =
              Recommender.recommend_by_songs ~model ~dataset:ds
                ~seed_titles:seeds ~limit:20
            in
            List.map (fun s -> (Song.title s, Song.artist s)) recs
        | Mode_artists ->
            (* Handle artist-based recommendations *)
            let recs =
              Recommender.recommend_by_artists ~model ~dataset:ds ~artists:seeds
                ~limit:20
            in
            List.map (fun s -> (Song.title s, Song.artist s)) recs
        | Mode_both ->
            (* Handle both songs and artists without partitioning *)
            let recs_songs =
              Recommender.recommend_by_songs ~model ~dataset:ds
                ~seed_titles:seeds ~limit:10
            in
            let recs_artists =
              Recommender.recommend_by_artists ~model ~dataset:ds ~artists:seeds
                ~limit:10
            in

            (* Combine results from both recommendations *)
            let combined_recs = recs_songs @ recs_artists in
            List.map (fun s -> (Song.title s, Song.artist s)) combined_recs)
end

(* ========= UI ========= *)

(** Global UI scaling factor for Bogue widgets. *)
let () = Theme.set_scale 1.8

(** [int_of_string_opt s] is [Some n] if [s] parses as an int, and [None]
    otherwise. It never raises. *)
let int_of_string_opt s = try Some (int_of_string s) with _ -> None

(** [remove_nth n lst] removes the element at index [n] (0-based) from [lst]. If
    [n] is out of bounds, [lst] is returned unchanged. *)
let remove_nth n lst =
  let rec aux i acc = function
    | [] -> List.rev acc
    | x :: xs ->
        if i = n then List.rev_append acc xs else aux (i + 1) (x :: acc) xs
  in
  aux 0 [] lst

(** [clamp x] clamps an integer color channel into the range [0, 255]. *)
let clamp x = max 0 (min 255 x)

(** [lighten_bg (r,g,b) amount] returns a new triple that is [amount] brighter
    on each channel, clamped to [0,255]. *)
let lighten_bg (r, g, b) amount =
  (clamp (r + amount), clamp (g + amount), clamp (b + amount))

(** Background used for cards in light mode. *)
let light_card_bg = L.opaque_bg (255, 255, 255)

(** Background used for cards in dark mode. *)
let dark_card_bg = L.opaque_bg (235, 235, 235)

(** [card_layouts] tracks all "card" layouts in the main UI so that their
    background can be updated when the theme changes.

    AF: the list contains every layout that visually behaves like a card. RI:
    layouts in the list are valid Bogue layouts that are currently part of the
    UI tree. *)
let card_layouts : L.t list ref = ref []

(** [button_wrappers] tracks all layouts that wrap buttons so that their
    backgrounds can be updated when the theme changes.

    AF: the list contains layouts that directly wrap buttons. RI: as with
    [card_layouts], all layouts stored here are live in the current UI. *)
let button_wrappers : L.t list ref = ref []

(** [flat_button btn] wraps [btn] in a small card-like tower layout, adds that
    layout to [button_wrappers], and returns it. *)
let flat_button btn =
  let lay = L.tower ~margins:4 ~background:light_card_bg [ L.resident btn ] in
  button_wrappers := lay :: !button_wrappers;
  lay

(** [card ?pad content] wraps [content] in a card-style tower layout with
    padding [pad], records that layout in [card_layouts], and returns it. *)
let card ?(pad = 12) content =
  let lay = L.tower ~margins:pad ~background:light_card_bg [ content ] in
  card_layouts := lay :: !card_layouts;
  lay

(** [create_main_ui initial_mode] constructs the main recommender dashboard
    layout for the given [initial_mode].

    AF:
    - The returned layout is a complete Bogue UI tree with three columns: seeds
      and CSV controls on the left, recommendations in the middle, and logs +
      theme controls on the right.
    - Several mutable references ([card_layouts], [button_wrappers],
      [log_messages], [seeds]) are used to keep track of the dynamic state of
      the UI.

    RI:
    - [seeds] stores user-provided seed strings in the order they were added.
      All strings in [seeds] are non-empty and trimmed.
    - [log_messages] contains at most [max_log_lines] entries, newest first.
    - [card_layouts] and [button_wrappers] contain only layouts that are still
      part of the main UI. They are cleared and rebuilt whenever a new main
      layout is created. *)
let create_main_ui initial_mode =
  (* Clear previous card/button references *)
  card_layouts := [];
  button_wrappers := [];

  (* In-memory list of user seed songs/artists. *)
  let seeds : string list ref = ref [] in

  (* Current mode (UI-only). *)
  let current_mode : seed_mode ref = ref initial_mode in

  (* Title *)
  let title = W.label ~fg:(0, 90, 140, 255) ~size:44 "ML Music Recommender" in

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
  let clear_log_btn = W.button "Clear Log" in

  (* Seed Input *)
  let seed_input =
    W.text_input ~prompt:"Enter a song or artist, then click Add" ~size:20 ()
  in
  let add_seed_btn = W.button "Add" in
  let clear_seed_btn = W.button "Clear" in

  (* Seeds display *)
  let seeds_display = W.text_display ~w:300 ~h:280 "Current seeds:\n(Empty)" in

  (* Precise seed deletion controls. *)
  let delete_seed_input =
    W.text_input ~prompt:"Index to delete (1..n)" ~size:18 ()
  in
  let delete_seed_btn = W.button "Delete seed" in

  (* Event log display *)
  let log_title = W.label ~size:20 "Event log" in
  let log_display = W.text_display ~w:340 ~h:260 "(No events yet)" in

  (* CSV file input *)
  let csv_input = W.text_input ~prompt:"Dataset CSV path" ~size:20 () in
  let load_csv_btn = W.button "Load CSV" in

  (* Mode title and status label (informational only). *)
  let mode_title = W.label ~size:16 "Recommendation mode:" in
  let mode_to_string = function
    | Mode_songs -> "Songs only"
    | Mode_artists -> "Artists only"
    | Mode_both -> "Songs + Artists"
  in
  let mode_status =
    W.label ~size:14 ("Current: " ^ mode_to_string initial_mode)
  in

  (* Recommendations panel. *)
  let recommend_btn = W.button "Recommend playlist" in
  let recs_display =
    W.text_display ~w:360 ~h:360 "Recommendations will appear here."
  in

  (* Update the seeds text display - show only last 15 seeds. *)
  let refresh_seeds_display () =
    match !seeds with
    | [] -> W.set_text seeds_display "Current seeds:\n(Empty)"
    | lst ->
        let total = List.length lst in
        let max_show = 15 in
        let shown =
          if total <= max_show then lst
          else
            let to_drop = total - max_show in
            List.fold_left
              (fun (i, acc) s ->
                if i < to_drop then (i + 1, acc) else (i + 1, acc @ [ s ]))
              (0, []) lst
            |> snd
        in
        let header =
          if total <= max_show then "Current seeds (indexed from 1):"
          else
            Printf.sprintf
              "Current seeds (showing last %d of %d, indexed from 1):" max_show
              total
        in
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

  (* Refresh log display from [log_messages]. *)
  let refresh_log_display () =
    let header = "" in
    let body =
      match !log_messages with
      | [] -> header ^ "\n(No events yet)"
      | lines -> header ^ "\n" ^ String.concat "\n" lines
    in
    W.set_text log_display body
  in

  (* Append a new log line. *)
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

  (* Add seed. *)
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

  (* Clear seeds. *)
  W.on_click
    ~click:(fun _ ->
      seeds := [];
      refresh_seeds_display ();
      W.set_text recs_display "Recommendations will appear here.";
      log_event "Cleared all seeds.")
    clear_seed_btn;

  (* Delete one seed by index. *)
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

  (* Clear log. *)
  W.on_click
    ~click:(fun _ ->
      log_messages := [];
      refresh_log_display ())
    clear_log_btn;

  (* Load CSV. *)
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

  (* Generate recommendations. *)
  W.on_click
    ~click:(fun _ ->
      let recs = Backend.recommend !current_mode !seeds in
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
    L.flat ~margins:6
      [
        flat_button add_seed_btn;
        flat_button clear_seed_btn;
        flat_button delete_seed_btn;
        L.resident delete_seed_input;
      ]
  in
  let csv_row =
    L.flat ~margins:6 [ L.resident csv_input; flat_button load_csv_btn ]
  in
  let title_row = L.flat [ L.resident title; flat_button about_btn ] in
  let theme_row =
    L.flat
      [
        flat_button light_mode_btn;
        flat_button dark_mode_btn;
        flat_button random_color_btn;
      ]
  in
  let mode_row =
    L.tower ~margins:6 [ L.resident mode_title; L.resident mode_status ]
  in

  let left_column =
    L.tower ~margins:15 ~clip:true
      [
        card (L.tower [ title_row ]);
        card (L.tower [ mode_row ]);
        card
          (L.tower
             [
               L.resident seed_input; L.resident seeds_display; seed_buttons_row;
             ]);
        card (L.tower [ csv_row ]);
      ]
  in

  let mid_column =
    L.tower ~margins:15
      [ card (flat_button recommend_btn); card (L.resident recs_display) ]
  in

  let right_column =
    L.tower ~margins:15
      [
        card (L.tower [ L.resident log_title; L.resident log_display ]);
        card (flat_button clear_log_btn);
        card (L.tower [ L.resident switch_bg_title; theme_row ]);
      ]
  in

  let main_layout =
    L.flat ~margins:25 ~background:light_bg
      [ left_column; mid_column; right_column ]
  in

  (* Light / Dark theme switching by changing main_layout background. *)
  W.on_click
    ~click:(fun _ ->
      L.set_background main_layout (Some light_bg);
      List.iter
        (fun lay -> L.set_background lay (Some light_card_bg))
        !card_layouts;
      List.iter
        (fun lay -> L.set_background lay (Some light_card_bg))
        !button_wrappers;
      log_event "Switched to Light theme.")
    light_mode_btn;

  W.on_click
    ~click:(fun _ ->
      L.set_background main_layout (Some dark_bg);
      List.iter
        (fun lay -> L.set_background lay (Some dark_card_bg))
        !card_layouts;
      List.iter
        (fun lay -> L.set_background lay (Some dark_card_bg))
        !button_wrappers;
      log_event "Switched to Dark theme.")
    dark_mode_btn;

  (* Random background theme. *)
  W.on_click
    ~click:(fun _ ->
      let r = Random.int 200 + 30 in
      let g = Random.int 200 + 30 in
      let b = Random.int 200 + 30 in
      let main_bg = L.opaque_bg (r, g, b) in
      let cr, cg, cb = lighten_bg (r, g, b) 25 in
      let card_bg = L.opaque_bg (cr, cg, cb) in

      L.set_background main_layout (Some main_bg);

      List.iter (fun lay -> L.set_background lay (Some card_bg)) !card_layouts;
      List.iter
        (fun lay -> L.set_background lay (Some card_bg))
        !button_wrappers;

      log_event "Switched to a random themed color scheme.")
    random_color_btn;

  (* About popup: modal info box on top of main_layout. *)
  W.on_click
    ~click:(fun _ ->
      Popup.info ~w:420 ~h:260 ~button:"Close" about_text main_layout)
    about_btn;

  main_layout

(** [create_splash_screen ()] constructs the initial splash layout and a
    reference that later receives the function needed to transition into the
    main UI.

    AF:
    - The returned layout is a single-page UI containing a title, two subtitle
      lines, and three selectable mode "cards".
    - [transition_ref] is initially [None] and later set by [run] to a function
      that launches the main UI.

    RI:
    - When the user clicks one of the mode labels, the callback checks
      [transition_ref]; if it is [Some f], then it calls [f mode] exactly once.
*)
let create_splash_screen () =
  (* Splash background with image. *)
  let splash_bg =
    try
      let img = Image.create "assets/splash_bg.png" in
      let style = Style.create ~background:(Style.Image img) () in
      L.style_bg style
    with _ ->
      (* Fallback to solid color if image not found. *)
      L.opaque_bg (30, 60, 100)
  in

  let title =
    W.label ~fg:(230, 140, 50, 255) ~size:45 "OCaml Music Recommender"
  in
  let subtitle_line1 = W.label ~fg:(30, 60, 100, 255) ~size:28 "Choose your" in
  let subtitle_line2 =
    W.label ~fg:(30, 60, 100, 255) ~size:28 "recommendation mode"
  in

  (* Mode labels act as buttons. *)
  let songs_label = W.label ~size:15 "Songs Only" in
  let artists_label = W.label ~size:15 "Artists Only" in
  let both_label = W.label ~size:15 "Songs + Artists" in

  (* Placeholder for transitioning to main UI. *)
  let transition_ref : (seed_mode -> unit) option ref = ref None in

  W.on_click
    ~click:(fun _ ->
      match !transition_ref with
      | Some f -> f Mode_songs
      | None -> ())
    songs_label;

  W.on_click
    ~click:(fun _ ->
      match !transition_ref with
      | Some f -> f Mode_artists
      | None -> ())
    artists_label;

  W.on_click
    ~click:(fun _ ->
      match !transition_ref with
      | Some f -> f Mode_both
      | None -> ())
    both_label;

  let button_card label =
    L.tower ~margins:15
      ~background:(L.opaque_bg (230, 140, 50))
      [ L.resident label ]
  in

  let buttons_row =
    L.flat ~margins:10
      [
        button_card songs_label;
        button_card artists_label;
        button_card both_label;
      ]
  in

  let subtitle_container =
    L.tower ~margins:0 [ L.resident subtitle_line1; L.resident subtitle_line2 ]
  in

  let splash_layout =
    L.tower ~margins:47 ~background:splash_bg
      [
        L.resident title;
        L.empty ~w:50 ~h:80 ();
        subtitle_container;
        buttons_row;
        L.empty ~w:50 ~h:130 ();
      ]
  in

  L.set_size ~w:735 ~h:745 splash_layout;
  (splash_layout, transition_ref)

(** [run ()] starts the Bogue event loop. It first shows the splash screen,
    then, when the user chooses a mode, it swaps to the main UI for that mode.
    This function is the entry point for the [ui] executable. *)
let run () =
  let splash_layout, transition_ref = create_splash_screen () in
  let board = Bogue.of_layout splash_layout in

  transition_ref :=
    Some
      (fun mode ->
        let main_layout = create_main_ui mode in
        let new_board = Bogue.of_layout main_layout in
        Bogue.run new_board);

  Bogue.run board

(** Main entry point: run the GUI. *)
let () = run ()
