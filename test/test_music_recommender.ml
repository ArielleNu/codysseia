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

let test_songs_by_artist_none _ =
  let s1 = make_song "1" "A" "X" [| 0.0 |] in
  let s2 = make_song "2" "B" "Y" [| 0.0 |] in
  let ds = Dataset.of_songs [ s1; s2 ] in
  let out = Dataset.songs_by_artist ds "Z" in
  assert_equal 0 (List.length out)

let test_songs_by_artist_single _ =
  let s1 = make_song "1" "A" "X" [| 0.0 |] in
  let s2 = make_song "2" "B" "Y" [| 0.0 |] in
  let ds = Dataset.of_songs [ s1; s2 ] in
  let out = Dataset.songs_by_artist ds "X" in
  assert_equal 1 (List.length out);
  assert_equal "1" (Song.id (List.hd out))

let test_songs_by_artist_multiple _ =
  let s1 = make_song "1" "A" "X" [| 0.0 |] in
  let s2 = make_song "2" "B" "X" [| 0.0 |] in
  let s3 = make_song "3" "C" "Y" [| 0.0 |] in
  let ds = Dataset.of_songs [ s1; s2; s3 ] in
  let out = Dataset.songs_by_artist ds "X" in
  assert_equal [ "1"; "2" ] (List.map Song.id out)

let test_songs_by_artist_case_insensitive _ =
  let s1 = make_song "1" "A" "Taylor Swift" [| 0.0 |] in
  let s2 = make_song "2" "B" "TAYLOR SWIFT" [| 0.0 |] in
  let s3 = make_song "3" "C" "Other" [| 0.0 |] in
  let ds = Dataset.of_songs [ s1; s2; s3 ] in

  let out = Dataset.songs_by_artist ds "taylor swift" in
  assert_equal [ "1"; "2" ] (List.map Song.id out)

let test_dataset_split_invalid_frac _ =
  let s = make_song "1" "A" "X" [| 0.5 |] in
  let ds = Dataset.of_songs [ s ] in
  let expected = Invalid_argument "Error: val_frac must be in (0,1)" in

  assert_raises expected (fun () ->
      ignore (Dataset.train_val_split ~val_frac:(-0.1) ds));
  assert_raises expected (fun () ->
      ignore (Dataset.train_val_split ~val_frac:1.5 ds))

let test_to_batches_invalid_size _ =
  let s = make_song "1" "A" "X" [| 1.0 |] in
  let ds = Dataset.of_songs [ s ] in
  let expected =
    Invalid_argument "Error: the size of the batch must be greater than zero"
  in
  assert_raises expected (fun () ->
      ignore (Dataset.to_batches ~batch_size:0 ds));
  assert_raises expected (fun () ->
      ignore (Dataset.to_batches ~batch_size:(-5) ds))

let test_to_batches_exact _ =
  let s1 = make_song "1" "A" "X" [| 0.0 |] in
  let s2 = make_song "2" "B" "X" [| 0.0 |] in
  let s3 = make_song "3" "C" "X" [| 0.0 |] in
  let s4 = make_song "4" "D" "X" [| 0.0 |] in
  let ds = Dataset.of_songs [ s1; s2; s3; s4 ] in

  let batches = Dataset.to_batches ~batch_size:2 ds in
  assert_equal 2 (List.length batches);
  assert_equal 2 (List.length (List.nth batches 0));
  assert_equal 2 (List.length (List.nth batches 1))

let test_to_batches_leftover _ =
  let mk i = make_song (string_of_int i) "T" "A" [| 0.0 |] in
  let ds = Dataset.of_songs (List.init 5 mk) in

  let batches = Dataset.to_batches ~batch_size:2 ds in
  let sizes = List.map List.length batches in
  assert_equal [ 2; 2; 1 ] sizes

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

(* ===================== CLASSIFIER TESTS ===================== *)

let test_centroid_valid _ =
  let s1 = make_song "1" "A" "X" [| 1.0; 2.0 |] in
  let s2 = make_song "2" "B" "Y" [| 3.0; 4.0 |] in
  let songs = [ s1; s2 ] in
  let hyper = { Classifier.k = 2; max_iters = 5 } in
  let model =
    Classifier.init ~hyperparams:hyper ~input_dim:2 |> fun m ->
    Classifier.train m songs
  in
  (* centroid 0 should be a float array of length 2 *)
  let c0 = Classifier.centroid model 0 in
  assert_equal ~printer:int_printer 2 (Array.length c0)

let test_centroid_invalid_index _ =
  let s = make_song "1" "A" "X" [| 1.0 |] in
  let model =
    Classifier.init ~hyperparams:{ k = 1; max_iters = 1 } ~input_dim:1
    |> fun m -> Classifier.train m [ s ]
  in
  let expected = Invalid_argument "Error: invalid cluster index" in
  assert_raises expected (fun () -> ignore (Classifier.centroid model (-1)));
  assert_raises expected (fun () -> ignore (Classifier.centroid model 999))

let test_save_and_load_model _ =
  let s1 = make_song "1" "A" "X" [| 0.5 |] in
  let s2 = make_song "2" "B" "Y" [| 1.5 |] in
  let songs = [ s1; s2 ] in
  let hyper = { Classifier.k = 1; max_iters = 5 } in
  let model =
    Classifier.init ~hyperparams:hyper ~input_dim:1 |> fun m ->
    Classifier.train m songs
  in

  (* Save and reload *)
  let path = Filename.temp_file "classifier_save" ".bin" in
  Classifier.save model path;
  let loaded = Classifier.load path in

  (* Models should behave identically *)
  let cid1 = Classifier.cluster_id loaded s1 in
  let cid2 = Classifier.cluster_id loaded s2 in

  assert_equal ~printer:int_printer cid1 (Classifier.cluster_id model s1);
  assert_equal ~printer:int_printer cid2 (Classifier.cluster_id model s2)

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

(* ===================== LOADER TEST ===================== *)

(* Helper: write a temp CSV file and return its path *)
let write_temp_file contents =
  let fname = Filename.temp_file "data_loader_test" ".csv" in
  let oc = open_out fname in
  output_string oc contents;
  close_out oc;
  fname

(* Tests for parse_float_field *)
let test_parse_float_ok _ =
  let v = Data_loader.parse_float_field ~line_number:3 "1.23" in
  assert_equal ~cmp:(fun a b -> abs_float (a -. b) < 1e-6) 1.23 v

let test_parse_float_error _ =
  match Data_loader.parse_float_field ~line_number:10 "abc" with
  | _ -> assert_failure "Expected Load_error"
  | exception Data_loader.Load_error msg ->
      assert_equal "Invalid float 'abc' on line 10" msg

(* Tests for normalize_features *)
let test_normalize_features_short _ =
  let arr = [| 1.0; 2.0; 3.0 |] in
  let out = Data_loader.normalize_features arr in
  assert_equal 3 (Array.length out);
  assert_equal 1.0 out.(0);
  assert_equal 2.0 out.(1);
  assert_equal 3.0 out.(2)

let test_normalize_features_loudness_tempo _ =
  let arr =
    [|
      0.;
      0.;
      0.;
      0.;
      0.;
      0.;
      -30.;
      (* index 6 loudness *)
      0.;
      125.;
      (* index 8 tempo *)
    |]
  in
  let out = Data_loader.normalize_features arr in
  assert_equal
    ~cmp:(fun a b -> abs_float (a -. b) < 1e-6)
    ~printer:string_of_float 0.5 out.(6);
  assert_equal
    ~cmp:(fun a b -> abs_float (a -. b) < 1e-6)
    ~printer:string_of_float 0.5 out.(8)

(* Tests for normalize_row *)
let test_normalize_row_equal _ =
  let row = [ "a"; "b"; "c" ] in
  let out = Data_loader.normalize_row 3 row in
  assert_equal row out

let test_normalize_row_trim _ =
  let row = [ "a"; "b"; "c"; "d" ] in
  let out = Data_loader.normalize_row 2 row in
  assert_equal [ "a"; "b" ] out

let test_normalize_row_pad _ =
  let row = [ "a" ] in
  let out = Data_loader.normalize_row 3 row in
  assert_equal [ "a"; ""; "" ] out

(* load_csv tests (including file errors) *)
let test_load_csv_nonexistent _ =
  match Data_loader.load_csv "does_not_exist_12345.csv" with
  | _ -> assert_failure "Expected Load_error"
  | exception Data_loader.Load_error msg ->
      assert_bool "expected 'Cannot open...'"
        (String.starts_with ~prefix:"Cannot open" msg)

let test_load_csv_empty _ =
  let p = write_temp_file "" in
  match Data_loader.load_csv p with
  | _ -> assert_failure "Expected Load_error"
  | exception Data_loader.Load_error msg ->
      assert_equal "CSV is empty or missing header row" msg

let csv_basic =
  "id,title,artist,feat1,feat2\n\
   1,Song A,\"['Artist A', 'spotify:artist:123456789012345']\",0.1,0.2\n\
   2,Song B,Artist B,0.3,0.4\n\n\
   3,Song C,Artist C,0.5,0.6\n"

let test_load_csv_basic _ =
  let p = write_temp_file csv_basic in
  let tbl = Data_loader.load_csv p in
  assert_equal [ "id"; "title"; "artist"; "feat1"; "feat2" ] tbl.headers;
  assert_equal 3 (List.length tbl.rows);
  match tbl.rows with
  | row1 :: _ ->
      assert_equal "1" (List.assoc "id" row1);
      assert_equal "Song A" (List.assoc "title" row1)
  | _ -> assert_failure "expected rows"

(* save_csv tests *)
let test_save_and_reload _ =
  let tbl =
    {
      Data_loader.headers = [ "id"; "title"; "artist"; "feat" ];
      rows =
        [
          [ ("id", "1"); ("title", "T1"); ("artist", "A1"); ("feat", "0.1") ];
          [ ("id", "2"); ("title", "T2"); ("artist", "A2"); ("feat", "0.2") ];
        ];
    }
  in
  let path = Filename.temp_file "save_test" ".csv" in
  Data_loader.save_csv tbl path;
  let tbl2 = Data_loader.load_csv path in
  assert_equal tbl.headers tbl2.headers;
  assert_equal 2 (List.length tbl2.rows)

(* filter_by_field *)
let test_filter_by_field _ =
  let p = write_temp_file csv_basic in
  let tbl = Data_loader.load_csv p in
  let filtered =
    Data_loader.filter_by_field tbl ~field:"Artist" ~value:"artist b"
  in
  assert_equal 1 (List.length filtered.rows);
  match filtered.rows with
  | [ row ] -> assert_equal "2" (List.assoc "id" row)
  | _ -> assert_failure "bad filter result"

let test_filter_by_field_none _ =
  let p = write_temp_file csv_basic in
  let tbl = Data_loader.load_csv p in
  let filtered = Data_loader.filter_by_field tbl ~field:"artist" ~value:"xxx" in
  assert_equal 0 (List.length filtered.rows)

(* remove_duplicates *)
let test_remove_duplicates _ =
  let headers = [ "id"; "title"; "artist"; "feat" ] in
  let rows =
    [
      [ ("id", "1"); ("title", "T1"); ("artist", "A1"); ("feat", "0.1") ];
      [ ("id", "1"); ("title", "T1dup"); ("artist", "A1"); ("feat", "0.2") ];
      [ ("id", "2"); ("title", "T2"); ("artist", "A2"); ("feat", "0.3") ];
    ]
  in
  let tbl = { Data_loader.headers; rows } in
  let dedup = Data_loader.remove_duplicates tbl ~keys:[ "ID" ] in
  assert_equal 2 (List.length dedup.rows);
  match dedup.rows with
  | [ row1; row2 ] ->
      assert_equal "1" (List.assoc "id" row1);
      assert_equal "T1" (List.assoc "title" row1);
      assert_equal "2" (List.assoc "id" row2)
  | _ -> assert_failure "unexpected dedup result"

(* print_table test - just for coverage *)
let test_print_table _ =
  let tbl =
    {
      Data_loader.headers = [ "id"; "title" ];
      rows =
        [
          [ ("id", "1"); ("title", "T1") ];
          [ ("id", "2"); ("title", "T2") ];
          [ ("id", "3"); ("title", "T3") ];
        ];
    }
  in
  Data_loader.print_table tbl ~max_rows:2

(* extract_artist_names *)
let test_extract_artist_basic _ =
  let s = "['Artist A','spotify:artist:123456789012345']" in
  let names = Data_loader.extract_artist_names s in
  assert_equal [ "Artist A" ] names

let test_extract_artist_none _ =
  assert_equal [] (Data_loader.extract_artist_names "Artist B feat X")

let test_extract_artist_multiple _ =
  let s = "['Artist A','Artist B','id123456789012345']" in
  let names = Data_loader.extract_artist_names s in
  assert_equal [ "Artist A"; "Artist B" ] names

(* song_of_row *)
let test_song_of_row_success _ =
  let headers = [ "id"; "title"; "artist"; "feat1"; "feat2" ] in
  let tbl = { Data_loader.headers; rows = [] } in
  let row =
    [
      ("id", "1");
      ("title", "My Song");
      ("artist", "['Artist A','spotify:artist:123456789012345']");
      ("feat1", "1.0");
      ("feat2", "2.0");
    ]
  in
  ignore (Data_loader.song_of_row ~line_number:5 tbl row : Song.t)

let test_song_of_row_missing_id _ =
  let headers = [ "id"; "title"; "artist"; "feat1" ] in
  let tbl = { Data_loader.headers; rows = [] } in
  let row = [ ("title", "T"); ("artist", "A"); ("feat1", "1.0") ] in
  match Data_loader.song_of_row ~line_number:7 tbl row with
  | _ -> assert_failure "Expected Load_error"
  | exception Data_loader.Load_error msg ->
      assert_equal "Missing column 'id' on line 7" msg

let test_song_of_row_no_feature_cols _ =
  let headers = [ "id"; "title"; "artist" ] in
  let tbl = { Data_loader.headers; rows = [] } in
  let row = [ ("id", "1"); ("title", "T"); ("artist", "A") ] in
  match Data_loader.song_of_row ~line_number:3 tbl row with
  | _ -> assert_failure "Expected Load_error"
  | exception Data_loader.Load_error msg ->
      assert_equal
        "No feature columns on line 3 (need at least one float feature)" msg

let test_song_of_row_missing_feature _ =
  let headers = [ "id"; "title"; "artist"; "feat1" ] in
  let tbl = { Data_loader.headers; rows = [] } in
  let row = [ ("id", "1"); ("title", "T"); ("artist", "A") ] in
  match Data_loader.song_of_row ~line_number:4 tbl row with
  | _ -> assert_failure "Expected Load_error"
  | exception Data_loader.Load_error msg ->
      assert_equal "Missing feature column 'feat1' on line 4" msg

let test_song_of_row_invalid_float _ =
  let headers = [ "id"; "title"; "artist"; "feat1" ] in
  let tbl = { Data_loader.headers; rows = [] } in
  let row =
    [ ("id", "1"); ("title", "T"); ("artist", "A"); ("feat1", "bad_float") ]
  in
  match Data_loader.song_of_row ~line_number:8 tbl row with
  | _ -> assert_failure "Expected Load_error"
  | exception Data_loader.Load_error msg ->
      assert_equal "Invalid float 'bad_float' on line 8" msg

(* load_songs: ensures deduplication occurs *)
let csv_songs_dup =
  "id,title,artist,feat1\n\
   1,Song A,Artist A,1.0\n\
   1,Song A Dup,Artist A,2.0\n\
   2,Song B,Artist B,3.0\n"

let test_load_songs_dedup _ =
  let p = write_temp_file csv_songs_dup in
  let songs = Data_loader.load_songs p in
  assert_equal 2 (List.length songs)

let test_song_make_empty_features _ =
  match Song.make ~id:"x" ~title:"Empty" ~artist:"A" ~features:[||] with
  | _ -> assert_failure "Expected Invalid_argument"
  | exception Invalid_argument msg ->
      assert_equal "Error for song.make: features must be non-empty" msg

(* ===================== TRAINER TESTS ===================== *)

let test_train_model_basic _ =
  (* Two distinct songs → nonzero variance *)
  let s1 = make_song "1" "A" "X" [| 0.0 |] in
  let s2 = make_song "2" "B" "X" [| 10.0 |] in
  let ds = Dataset.of_songs [ s1; s2 ] in

  let hyper = { Classifier.k = 1; max_iters = 10 } in
  let model, stats = Trainer.train_model ~hyperparams:hyper ds in

  assert_equal ~printer:int_printer 1 stats.num_clusters;

  (* Compute expected variance *)
  let sum_d, count =
    List.fold_left
      (fun (s, c) song ->
        let cid = Classifier.cluster_id model song in
        let d = Classifier.distance model song cid in
        (s +. d, c + 1))
      (0.0, 0) (Dataset.to_list ds)
  in
  let expected = sum_d /. float_of_int count in

  assert_equal ~printer:float_printer expected stats.within_cluster_variance

let test_train_model_identical_songs _ =
  (* All features identical → variance = 0.0 *)
  let s1 = make_song "1" "A" "X" [| 5.0 |] in
  let s2 = make_song "2" "B" "X" [| 5.0 |] in
  let s3 = make_song "3" "C" "X" [| 5.0 |] in
  let ds = Dataset.of_songs [ s1; s2; s3 ] in

  let hyper = { Classifier.k = 1; max_iters = 10 } in
  let _, stats = Trainer.train_model ~hyperparams:hyper ds in

  assert_equal ~printer:float_printer 0.0 stats.within_cluster_variance;
  assert_equal ~printer:int_printer 1 stats.num_clusters

(* ===================== TEST SUITE ===================== *)

let tests =
  "music_recommender tests"
  >::: [
         "dataset_split" >:: test_dataset_split;
         "dataset_roundtrip" >:: test_dataset_roundtrip;
         "dataset_split_invalid_frac" >:: test_dataset_split_invalid_frac;
         "to_batches_invalid" >:: test_to_batches_invalid_size;
         "to_batches_exact" >:: test_to_batches_exact;
         "to_batches_leftover" >:: test_to_batches_leftover;
         "songs_by_artist_none" >:: test_songs_by_artist_none;
         "songs_by_artist_single" >:: test_songs_by_artist_single;
         "songs_by_artist_multiple" >:: test_songs_by_artist_multiple;
         "songs_by_artist_case" >:: test_songs_by_artist_case_insensitive;
         "recommend_basic" >:: test_recommend_basic;
         "recommend_limit_exceeds_dataset"
         >:: test_recommend_limit_exceeds_dataset;
         "recommend_unknown_seed" >:: test_recommend_unknown_seed;
         "centroid_valid" >:: test_centroid_valid;
         "centroid_invalid" >:: test_centroid_invalid_index;
         "classifier_save_load" >:: test_save_and_load_model;
         "evaluator_simple" >:: test_evaluator_simple;
         "evaluator_single_song" >:: test_evaluator_single_song;
         "debug_report_nonempty" >:: test_debug_report_nonempty;
         "debug_report_multiple" >:: test_debug_report_multiple;
         "parse_float_ok" >:: test_parse_float_ok;
         "parse_float_err" >:: test_parse_float_error;
         "normalize_short" >:: test_normalize_features_short;
         "normalize_full" >:: test_normalize_features_loudness_tempo;
         "norm_row_equal" >:: test_normalize_row_equal;
         "norm_row_trim" >:: test_normalize_row_trim;
         "norm_row_pad" >:: test_normalize_row_pad;
         "csv_no_file" >:: test_load_csv_nonexistent;
         "csv_empty" >:: test_load_csv_empty;
         "csv_basic" >:: test_load_csv_basic;
         "csv_save_reload" >:: test_save_and_reload;
         "filter_match" >:: test_filter_by_field;
         "filter_none" >:: test_filter_by_field_none;
         "dedup" >:: test_remove_duplicates;
         "print_table" >:: test_print_table;
         "artist_basic" >:: test_extract_artist_basic;
         "artist_none" >:: test_extract_artist_none;
         "artist_multi" >:: test_extract_artist_multiple;
         "song_success" >:: test_song_of_row_success;
         "song_missing_id" >:: test_song_of_row_missing_id;
         "song_no_feature_cols" >:: test_song_of_row_no_feature_cols;
         "song_missing_feature" >:: test_song_of_row_missing_feature;
         "song_invalid_float" >:: test_song_of_row_invalid_float;
         "load_songs_dedup" >:: test_load_songs_dedup;
         "song_make_empty_features" >:: test_song_make_empty_features;
         "trainer_basic" >:: test_train_model_basic;
         "trainer_identical" >:: test_train_model_identical_songs;
       ]

let () = run_test_tt_main tests
