(** AF: A value of type [stats] summarizes properties of a trained model.
    - [within_cluster_variance] represents the mean squared distance from each
      song to its assigned centroid.
    - [num_clusters] is the number of clusters used during training.

    RI:
    - [within_cluster_variance] must be >= 0.
    - [num_clusters] must be > 0. *)

type stats = {
  within_cluster_variance : float;
  num_clusters : int;
}

let train_model ~hyperparams ds =
  let songs = Dataset.to_list ds in
  match songs with
  | [] -> invalid_arg "Error: empty dataset"
  | first :: _ ->
      let input_dim = Array.length (Song.features first) in
      let model = Classifier.init ~hyperparams ~input_dim in
      let model = Classifier.train model songs in
      (* compute variance within the cluster*)
      let sum_sq = ref 0.0 in
      let count = ref 0 in
      List.iter
        (fun s ->
          let cid = Classifier.cluster_id model s in
          let d = Classifier.distance model s cid in
          sum_sq := !sum_sq +. d;
          incr count)
        songs;
      let variance =
        if !count = 0 then 0.0 else !sum_sq /. float_of_int !count
      in
      let stats =
        { within_cluster_variance = variance; num_clusters = hyperparams.k }
      in
      (model, stats)
