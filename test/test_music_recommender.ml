open OUnit2
open Music_recommender

(* ===================== PRINTERS ===================== *)

let float_printer = string_of_float
let int_printer = string_of_int
let string_printer = Fun.id

(* Helper to create songs *)
let make_song id title artist feats =
  Song.make ~id ~title ~artist ~features:feats

(* ===================== DATASET TESTS ===================== *)

let test_dataset_split _ =
  let s1 = make_song "1" "A" "X" [| 0.1; 0.2 |] in
  let s2 = make_song "2" "B" "Y" [| 0.3; 0.4 |] in
  let s3 = make_song "3" "C" "X" [| 0.5; 0.6 |] in
  let ds = Dataset.of_songs [ s1; s2; s3 ] in
  let train_ds, val_ds = Dataset.train_val_split ~val_frac:0.33 ds in
  assert_bool "train set non-empty" (Dataset.size train_ds > 0);
  assert_bool "val set non-empty" (Dataset.size val_ds > 0);
  assert_equal ~printer:int_printer 3
    (Dataset.size train_ds + Dataset.size val_ds)

let test_dataset_roundtrip _ =
  let s1 = make_song "1" "A" "X" [| 0.5 |] in
  let s2 = make_song "2" "B" "Y" [| 1.0 |] in
  let ds = Dataset.of_songs [ s1; s2 ] in
  let lst = Dataset.to_list ds in
  assert_equal ~printer:int_printer 2 (List.length lst);
  assert_equal ~printer:string_printer "1" (Song.id (List.hd lst))

let test_dataset_split_invalid_frac _ =
  let s = make_song "1" "A" "X" [| 0.5 |] in
  let ds = Dataset.of_songs [ s ] in
  let expected = Invalid_argument "Error: val_frac must be in (0,1)" in

  assert_raises expected (fun () ->
      ignore (Dataset.train_val_split ~val_frac:(-0.1) ds));
  assert_raises expected (fun () ->
      ignore (Dataset.train_val_split ~val_frac:1.5 ds))

(* ===================== RECOMMENDER TESTS ===================== *)

let test_recommend_basic _ =
  let s1 = make_song "1" "A" "X" [| 1.0; 0.0 |] in
  let s2 = make_song "2" "B" "X" [| 0.9; 0.1 |] in
  let s3 = make_song "3" "C" "Y" [| 0.0; 1.0 |] in
  let s4 = make_song "4" "D" "Y" [| 0.0; 0.9 |] in
  let ds = Dataset.of_songs [ s1; s2; s3; s4 ] in

  let songs = Dataset.to_list ds in
  let input_dim = Array.length (Song.features s1) in
  let hyperparams = { Classifier.k = 2; max_iters = 5 } in
  let model =
    Classifier.init ~hyperparams ~input_dim |> fun m -> Classifier.train m songs
  in

  let recs =
    Recommender.recommend_by_songs ~model ~dataset:ds ~seed_ids:[ "1" ] ~limit:2
  in

  assert_bool "no seed in results"
    (List.for_all (fun s -> Song.id s <> "1") recs);

  assert_equal ~printer:int_printer 2 (List.length recs)

let test_recommend_limit_exceeds_dataset _ =
  let s1 = make_song "1" "A" "X" [| 1.0 |] in
  let s2 = make_song "2" "B" "Y" [| 2.0 |] in
  let ds = Dataset.of_songs [ s1; s2 ] in
  let hyper = { Classifier.k = 1; max_iters = 5 } in
  let model =
    Classifier.init ~hyperparams:hyper ~input_dim:1 |> fun m ->
    Classifier.train m [ s1; s2 ]
  in

  let recs =
    Recommender.recommend_by_songs ~model ~dataset:ds ~seed_ids:[ "1" ]
      ~limit:10
  in

  (* Only one non-seed song exists *)
  assert_equal ~printer:int_printer 1 (List.length recs)

let test_recommend_unknown_seed _ =
  let s = make_song "1" "A" "X" [| 1.0 |] in
  let ds = Dataset.of_songs [ s ] in
  let hyper = { Classifier.k = 1; max_iters = 5 } in
  let model =
    Classifier.init ~hyperparams:hyper ~input_dim:1 |> fun m ->
    Classifier.train m [ s ]
  in

  let recs =
    Recommender.recommend_by_songs ~model ~dataset:ds ~seed_ids:[ "999" ]
      ~limit:5
  in

  (* Unknown ID yields no recommendations *)
  assert_equal ~printer:int_printer 0 (List.length recs)

(* ===================== EVALUATOR TESTS ===================== *)

let test_evaluator_simple _ =
  let s1 = make_song "1" "A" "X" [| 1.0 |] in
  let s2 = make_song "2" "B" "Y" [| 3.0 |] in
  let ds = Dataset.of_songs [ s1; s2 ] in

  let hyper = { Classifier.k = 1; max_iters = 10 } in
  let model =
    Classifier.init ~hyperparams:hyper ~input_dim:1 |> fun m ->
    Classifier.train m [ s1; s2 ]
  in

  (* Compute expected values using the classifier itself *)
  let compute_expected songs =
    List.fold_left
      (fun (sum_d, max_d, count) song ->
        let cid = Classifier.cluster_id model song in
        let d = Classifier.distance model song cid in
        (sum_d +. d, Float.max max_d d, count + 1))
      (0.0, 0.0, 0) songs
  in

  let sum_d, max_d, count = compute_expected (Dataset.to_list ds) in
  let expected_avg = sum_d /. float_of_int count in

  let res = Evaluator.evaluate model ds in

  assert_equal ~printer:float_printer expected_avg res.avg_distance;
  assert_equal ~printer:float_printer max_d res.max_distance;
  assert_equal ~printer:int_printer count res.num_samples

let test_evaluator_single_song _ =
  let s = make_song "1" "A" "X" [| 5.0 |] in
  let ds = Dataset.of_songs [ s ] in
  let hyper = { Classifier.k = 1; max_iters = 1 } in
  let model =
    Classifier.init ~hyperparams:hyper ~input_dim:1 |> fun m ->
    Classifier.train m [ s ]
  in

  let res = Evaluator.evaluate model ds in

  assert_equal ~printer:float_printer 0.0 res.avg_distance;
  assert_equal ~printer:float_printer 0.0 res.max_distance;
  assert_equal ~printer:int_printer 1 res.num_samples

let test_debug_report_nonempty _ =
  let s = make_song "1" "A" "X" [| 1.0 |] in
  let hyper = { Classifier.k = 1; max_iters = 1 } in
  let model =
    Classifier.init ~hyperparams:hyper ~input_dim:1 |> fun m ->
    Classifier.train m [ s ]
  in

  let out = Evaluator.debug_report model [ s ] in
  assert_bool "contains id" (String.contains out '1');
  assert_bool "contains title" (String.contains out 'A');
  assert_bool "contains cluster label" (String.contains out 'c');
  assert_bool "contains distance" (String.contains out '0')

let test_debug_report_multiple _ =
  let s1 = make_song "1" "A" "X" [| 1.0 |] in
  let s2 = make_song "2" "B" "Y" [| 2.0 |] in
  let hyper = { Classifier.k = 1; max_iters = 1 } in
  let model =
    Classifier.init ~hyperparams:hyper ~input_dim:1 |> fun m ->
    Classifier.train m [ s1; s2 ]
  in

  let out = Evaluator.debug_report model [ s1; s2 ] in

  assert_bool "contains id 1" (String.contains out '1');
  assert_bool "contains id 2" (String.contains out '2');
  assert_bool "contains newline" (String.contains out '\n')

(* ===================== TEST SUITE ===================== *)

let tests =
  "music_recommender tests"
  >::: [
         "dataset_split" >:: test_dataset_split;
         "dataset_roundtrip" >:: test_dataset_roundtrip;
         "dataset_split_invalid_frac" >:: test_dataset_split_invalid_frac;
         "recommend_basic" >:: test_recommend_basic;
         "recommend_limit_exceeds_dataset"
         >:: test_recommend_limit_exceeds_dataset;
         "recommend_unknown_seed" >:: test_recommend_unknown_seed;
         "evaluator_simple" >:: test_evaluator_simple;
         "evaluator_single_song" >:: test_evaluator_single_song;
         "debug_report_nonempty" >:: test_debug_report_nonempty;
         "debug_report_multiple" >:: test_debug_report_multiple;
       ]

let () = run_test_tt_main tests
