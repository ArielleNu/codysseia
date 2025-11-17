open OUnit2
open Music_recommender

let float_printer = string_of_float

let make_song id title artist feats =
  Song.make ~id ~title ~artist ~features:feats

let test_dataset_split _ =
  let s1 = make_song "1" "A" "X" [| 0.1; 0.2 |] in
  let s2 = make_song "2" "B" "Y" [| 0.3; 0.4 |] in
  let s3 = make_song "3" "C" "X" [| 0.5; 0.6 |] in
  let ds = Dataset.of_songs [ s1; s2; s3 ] in
  let train_ds, val_ds = Dataset.train_val_split ~val_frac:0.33 ds in
  assert_bool "non-empty train" (Dataset.size train_ds > 0);
  assert_bool "non-empty val" (Dataset.size val_ds > 0);
  assert_equal ~printer:string_of_int 3
    (Dataset.size train_ds + Dataset.size val_ds)

let test_recommend_basic _ =
  let s1 = make_song "1" "A" "X" [| 1.0; 0.0 |] in
  let s2 = make_song "2" "B" "X" [| 0.9; 0.1 |] in
  let s3 = make_song "3" "C" "Y" [| 0.0; 1.0 |] in
  let s4 = make_song "4" "D" "Y" [| 0.0; 0.9 |] in
  let ds = Dataset.of_songs [ s1; s2; s3; s4 ] in
  let songs = Dataset.to_list ds in
  let first = List.hd songs in
  let input_dim = Array.length (Song.features first) in
  let hyperparams = { Classifier.k = 2; max_iters = 5 } in
  let model =
    Classifier.init ~hyperparams ~input_dim |> fun m -> Classifier.train m songs
  in
  let recs =
    Recommender.recommend_by_songs ~model ~dataset:ds ~seed_ids:[ "1" ] ~limit:2
  in
  (* Should not recommend the seed itself. *)
  assert_bool "no seed in recs" (List.for_all (fun s -> Song.id s <> "1") recs)

let tests =
  "music_recommender tests"
  >::: [
         "dataset_split" >:: test_dataset_split;
         "recommend_basic" >:: test_recommend_basic;
       ]

let () = run_test_tt_main tests
