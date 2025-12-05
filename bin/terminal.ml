(** Command-line interface for the music recommender application. This module
    implements the [music_recommender] executable that can train, evaluate, and
    query the model from the terminal. *)

open Music_recommender

(** [print_usage ()] prints a usage string to standard error describing the
    available subcommands and their arguments. *)
let print_usage () =
  prerr_endline
    "Usage (If terminal version was run as main program, otherwise use dune exec\n\
    \    bin/terminal.exe -- ...):\n\
    \  music_recommender train <data_path> <model_path> <k> <max_iters>\n\
    \  music_recommender eval <data_path> <model_path>\n\
    \  music_recommender recommend_ids <data_path> <model_path> \
     <comma_separated_ids> <limit>\n\
    \  music_recommender recommend_artists <data_path> <model_path> \
     <comma_separated_artists> <limit>"

(** [parse_int name s] parses [s] as an integer. If parsing fails, it raises
    [Invalid_argument] with a helpful message that mentions [name]. *)
let parse_int name s =
  try int_of_string s
  with Failure _ ->
    invalid_arg (Printf.sprintf "could not parse %s: %s" name s)

(** [parse_int_arg name s] is a positive integer parsed from [s]. Raises
    [Invalid_argument] if [s] does not parse or the result is non-positive. *)
let parse_int_arg name s =
  let v = parse_int name s in
  if v <= 0 then invalid_arg (name ^ " must be > 0");
  v

(** [split_on_comma s] splits [s] on commas, trims whitespace around each
    fragment, and discards empty strings. *)
let split_on_comma s =
  s |> String.split_on_char ',' |> List.map String.trim
  |> List.filter (fun x -> x <> "")

(** [dedupe_songs_by_id songs] returns a list of songs in the same order as
    [songs] but with duplicate IDs (as given by [Song.id]) removed, keeping the
    first occurrence.

    AF: the returned list represents the same multiset of song IDs as [songs]
    but without duplicates. RI: all songs in the result are elements of the
    input list. *)
let dedupe_songs_by_id (songs : Song.t list) : Song.t list =
  let module S = Set.Make (String) in
  let _, acc =
    List.fold_left
      (fun (seen, acc) s ->
        let id = Song.id s in
        if S.mem id seen then (seen, acc) else (S.add id seen, s :: acc))
      (S.empty, []) songs
  in
  List.rev acc

(** [take n lst] returns at most the first [n] elements of [lst], or all of
    [lst] if it is shorter. It never raises. *)
let take n lst =
  let rec aux i acc = function
    | [] -> List.rev acc
    | _ when i = 0 -> List.rev acc
    | x :: xs -> aux (i - 1) (x :: acc) xs
  in
  aux n [] lst

(** [handle_train data_path model_path k_str iters_str] loads data from
    [data_path], trains a model with hyperparameters parsed from [k_str] and
    [iters_str], and saves the resulting model to [model_path]. *)
let handle_train data_path model_path k_str iters_str =
  let k = parse_int_arg "k" k_str in
  let max_iters = parse_int_arg "max_iters" iters_str in
  Random.self_init ();
  try
    let songs = Data_loader.load_songs data_path in
    let ds = Dataset.of_songs songs in
    let hyperparams : Classifier.hyperparams = { k; max_iters } in
    let model, stats = Trainer.train_model ~hyperparams ds in
    Classifier.save model model_path;
    Printf.printf
      "Training\n   complete.\nClusters: %d\nWithin-cluster variance: %.4f\n%!"
      stats.num_clusters stats.within_cluster_variance
  with
  | Data_loader.Load_error msg -> prerr_endline ("Data loading error: " ^ msg)
  | Invalid_argument msg -> prerr_endline ("Invalid argument: " ^ msg)

(** [handle_eval data_path model_path] loads data and a saved model and prints
    evaluation statistics (sample count, average distance, maximum distance). *)
let handle_eval data_path model_path =
  try
    let songs = Data_loader.load_songs data_path in
    let ds = Dataset.of_songs songs in
    let model = Classifier.load model_path in
    let res = Evaluator.evaluate model ds in
    Printf.printf
      "Evaluation:\nSamples: %d\nAvg distance: %.4f\nMax distance: %.4f\n%!"
      res.num_samples res.avg_distance res.max_distance
  with
  | Data_loader.Load_error msg -> prerr_endline ("Data loading error: " ^ msg)
  | Invalid_argument msg -> prerr_endline ("Invalid argument: " ^ msg)

(** [handle_recommend_ids data_path model_path id_str limit_str] loads data and
    a saved model, parses [id_str] as a comma-separated list of song IDs, and
    prints up to [limit_str] recommendations. To increase diversity, it
    initially requests three times [limit] songs, then deduplicates and
    truncates. *)
let handle_recommend_ids data_path model_path id_str limit_str =
  let seed_titles = split_on_comma id_str in
  let limit = parse_int_arg "limit" limit_str in
  try
    let songs = Data_loader.load_songs data_path in
    let ds = Dataset.of_songs songs in
    let model = Classifier.load model_path in
    let recs =
      Recommender.recommend_by_songs ~model ~dataset:ds ~seed_titles
        ~limit:(limit * 3)
      |> dedupe_songs_by_id |> take limit
    in
    List.iter
      (fun s ->
        Printf.printf "%s | %s | %s\n" (Song.id s) (Song.title s)
          (Song.artist s))
      recs
  with
  | Data_loader.Load_error msg -> prerr_endline ("Data loading error: " ^ msg)
  | Invalid_argument msg -> prerr_endline ("Invalid argument: " ^ msg)

(** [handle_recommend_artists data_path model_path artists_str limit_str]
    behaves like [handle_recommend_ids], but seeds the recommender using artist
    names instead of song IDs. *)
let handle_recommend_artists data_path model_path artists_str limit_str =
  let artists = split_on_comma artists_str in
  let limit = parse_int_arg "limit" limit_str in
  try
    let songs = Data_loader.load_songs data_path in
    let ds = Dataset.of_songs songs in
    let model = Classifier.load model_path in
    let recs =
      Recommender.recommend_by_artists ~model ~dataset:ds ~artists
        ~limit:(limit * 3)
      |> dedupe_songs_by_id |> take limit
    in
    List.iter
      (fun s ->
        Printf.printf "%s | %s | %s\n" (Song.id s) (Song.title s)
          (Song.artist s))
      recs
  with
  | Data_loader.Load_error msg -> prerr_endline ("Data loading error: " ^ msg)
  | Invalid_argument msg -> prerr_endline ("Invalid argument: " ^ msg)

(** Main entry point for the terminal executable.

    It inspects [Sys.argv] to choose a subcommand:
    - [train]: train and save a model.
    - [eval]: evaluate a saved model on a dataset.
    - [recommend_ids]: recommend by song IDs.
    - [recommend_artists]: recommend by artist names. *)
let () =
  match Array.to_list Sys.argv with
  | [ _; "train"; data_path; model_path; k; iters ] ->
      handle_train data_path model_path k iters
  | [ _; "eval"; data_path; model_path ] -> handle_eval data_path model_path
  | [ _; "recommend_ids"; data_path; model_path; ids; limit ] ->
      handle_recommend_ids data_path model_path ids limit
  | [ _; "recommend_artists"; data_path; model_path; artists; limit ] ->
      handle_recommend_artists data_path model_path artists limit
  | _ -> print_usage ()
