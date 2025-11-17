let print_usage () =
  prerr_endline
    "Usage:\n\
    \  music_recommender train <data_path> <model_path> <k> <max_iters>\n\
    \  music_recommender eval <data_path> <model_path>\n\
    \  music_recommender recommend_ids <data_path> <model_path> \
     <comma_separated_ids> <limit>\n\
    \  music_recommender recommend_artists <data_path> <model_path> \
     <comma_separated_artists> <limit>"

let () = print_endline "Hello, World!"
