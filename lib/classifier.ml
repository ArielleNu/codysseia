type hyperparams = {
  k : int;
  max_iters : int;
}
(** AF: [t] represents a k-means model with [k] centroids in [input_dim]
    dimensions. The centroids approximate clusters of similar songs in feature
    space. RI: [k > 0]; [input_dim > 0]; [Array.length centroids = k]; each
    centroid has length [input_dim]. *)

type t = {
  hyperparams : hyperparams;
  input_dim : int;
  mutable centroids : float array array;
}

let init ~hyperparams ~input_dim =
  if hyperparams.k <= 0 then invalid_arg "Error: k must be greater than zero";
  if input_dim <= 0 then
    invalid_arg "Error: the input dimension must be greater than zero";
  let k = hyperparams.k in
  let zero_centroid () = Array.make input_dim 0.0 in
  let centroids = Array.init k (fun _ -> zero_centroid ()) in
  { hyperparams; input_dim; centroids }

(* [float_array_copy a] returns a fresh copy of array [a]. *)
let float_array_copy a = Array.init (Array.length a) (fun i -> a.(i))

(* [sq_euclidean v1 v2] returns squared Euclidean distance between vectors. *)
let sq_euclidean v1 v2 =
  let len = Array.length v1 in
  let acc = ref 0.0 in
  for i = 0 to len - 1 do
    let d = v1.(i) -. v2.(i) in
    acc := !acc +. (d *. d)
  done;
  !acc

(* [nearest_centroid model features] returns (cid, dist) of the closest
   centroid. *)
let nearest_centroid model features =
  let best_idx = ref 0 in
  let best_dist = ref max_float in
  for cid = 0 to Array.length model.centroids - 1 do
    let c = model.centroids.(cid) in
    let d = sq_euclidean features c in
    if d < !best_dist then (
      best_dist := d;
      best_idx := cid)
  done;
  (!best_idx, !best_dist)

let train model songs =
  let k = model.hyperparams.k in
  (* Initialize centroids from random distinct songs. *)
  let song_array = Array.of_list songs in
  let n = Array.length song_array in
  if n < k then invalid_arg "Error: number of songs must be >= k";
  let indices = Array.init n (fun i -> i) in
  (* Shuffle and take first k for initialization. *)
  let () =
    let len = Array.length indices in
    for i = len - 1 downto 1 do
      let j = Random.int (i + 1) in
      let tmp = indices.(i) in
      indices.(i) <- indices.(j);
      indices.(j) <- tmp
    done
  in
  for cid = 0 to k - 1 do
    let song = song_array.(indices.(cid)) in
    model.centroids.(cid) <- float_array_copy (Song.features song)
  done;

  let assignments = Array.make n 0 in
  let max_iters = model.hyperparams.max_iters in

  let rec loop iter =
    if iter > max_iters then ()
    else
      let changed = ref false in
      for i = 0 to n - 1 do
        let feats = Song.features song_array.(i) in
        let cid, _ = nearest_centroid model feats in
        if assignments.(i) <> cid then (
          assignments.(i) <- cid;
          changed := true)
      done;

      if not !changed then ()
      else
        let dim = model.input_dim in
        let sums = Array.init k (fun _ -> Array.make dim 0.0) in
        let counts = Array.make k 0 in
        for i = 0 to n - 1 do
          let cid = assignments.(i) in
          let feats = Song.features song_array.(i) in
          counts.(cid) <- counts.(cid) + 1;
          for d = 0 to dim - 1 do
            sums.(cid).(d) <- sums.(cid).(d) +. feats.(d)
          done
        done;
        for cid = 0 to k - 1 do
          if counts.(cid) > 0 then
            for d = 0 to dim - 1 do
              sums.(cid).(d) <- sums.(cid).(d) /. float_of_int counts.(cid)
            done
          else
            (* If a cluster got no points, reinitialize it randomly. *)
            let rand_idx = Random.int n in
            sums.(cid) <- float_array_copy (Song.features song_array.(rand_idx))
        done;
        model.centroids <- sums;
        loop (iter + 1)
  in
  loop 1;
  model

let cluster_id model song =
  let feats = Song.features song in
  let idx, _ = nearest_centroid model feats in
  idx

let centroid model cid =
  if cid < 0 || cid >= Array.length model.centroids then
    invalid_arg "Error: invalid cluster index";
  float_array_copy model.centroids.(cid)

let distance model song cid =
  if cid < 0 || cid >= Array.length model.centroids then
    invalid_arg "Error: invalid cluster index";
  let feats = Song.features song in
  sq_euclidean feats model.centroids.(cid)

(* Saves the model locally*)
let save model path =
  let oc = open_out_bin path in
  Marshal.to_channel oc model [];
  close_out oc

(* Loads the model from local*)
let load path =
  let ic = open_in_bin path in
  let model : t = Marshal.from_channel ic in
  close_in ic;
  model
