open Music_recommender

let print_usage () =
  prerr_endline
    "Usage:\n\
    \  music_recommender train <data_path> <model_path> <k> <max_iters>\n\
    \  music_recommender eval <data_path> <model_path>\n\
    \  music_recommender recommend_ids <data_path> <model_path> \
     <comma_separated_ids> <limit>\n\
    \  music_recommender recommend_artists <data_path> <model_path> \
     <comma_separated_artists> <limit>"

let parse_int name s =
  try int_of_string s
  with Failure _ ->
    invalid_arg (Printf.sprintf "could not parse %s: %s" name s)

let parse_int_arg name s =
  let v = parse_int name s in
  if v <= 0 then invalid_arg (name ^ " must be > 0");
  v

let split_on_comma s =
  s |> String.split_on_char ',' |> List.map String.trim
  |> List.filter (fun x -> x <> "")

let dedupe_songs_by_id (songs : Song.t list) : Song.t list =
  let module S = Set.Make (String) in
  let rec loop seen acc = function
    | [] -> List.rev acc
    | s :: rest ->
        let id = Song.id s in
        if S.mem id seen then loop seen acc rest
        else loop (S.add id seen) (s :: acc) rest
  in
  loop S.empty [] songs

let take n lst =
  let rec aux i acc = function
    | [] -> List.rev acc
    | _ when i = 0 -> List.rev acc
    | x :: xs -> aux (i - 1) (x :: acc) xs
  in
  aux n [] lst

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

let handle_recommend_ids data_path model_path id_str limit_str =
  let seed_ids = split_on_comma id_str in
  let limit = parse_int_arg "limit" limit_str in
  try
    let songs = Data_loader.load_songs data_path in
    let ds = Dataset.of_songs songs in
    let model = Classifier.load model_path in
    let recs =
      Recommender.recommend_by_songs ~model ~dataset:ds ~seed_ids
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
