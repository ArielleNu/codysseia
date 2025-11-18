type result = {
  avg_distance : float;
  max_distance : float;
  num_samples : int;
}

let evaluate model ds =
  let songs = Dataset.to_list ds in
  let sum_dist, max_dist, count =
    List.fold_left
      (fun (sum_d, max_d, n) song ->
        let cid = Classifier.cluster_id model song in
        let d = Classifier.distance model song cid in
        (sum_d +. d, Float.max max_d d, n + 1))
      (0.0, 0.0, 0) songs
  in
  let avg = if count = 0 then 0.0 else sum_dist /. float_of_int count in
  { avg_distance = avg; max_distance = max_dist; num_samples = count }

let debug_report model songs =
  let buf = Buffer.create 256 in
  List.iter
    (fun song ->
      let cid = Classifier.cluster_id model song in
      let d = Classifier.distance model song cid in
      Buffer.add_string buf
        (Printf.sprintf "%s | %s | %s | cluster=%d | dist=%.4f\n" (Song.id song)
           (Song.title song) (Song.artist song) cid d))
    songs;
  Buffer.contents buf
