let cosine_similarity v1 v2 =
  let len = Array.length v1 in
  let dot = ref 0.0 in
  let n1 = ref 0.0 in
  let n2 = ref 0.0 in
  for i = 0 to len - 1 do
    let x = v1.(i) in
    let y = v2.(i) in
    dot := !dot +. (x *. y);
    n1 := !n1 +. (x *. x);
    n2 := !n2 +. (y *. y)
  done;
  let n1 = sqrt !n1 in
  let n2 = sqrt !n2 in
  if n1 = 0.0 || n2 = 0.0 then 0.0 else !dot /. (n1 *. n2)

let average_features songs =
  match songs with
  | [] -> None
  | first :: _ ->
      let dim = Array.length (Song.features first) in
      let sum = Array.make dim 0.0 in
      let count = ref 0 in
      List.iter
        (fun s ->
          let feats = Song.features s in
          for i = 0 to dim - 1 do
            sum.(i) <- sum.(i) +. feats.(i)
          done;
          incr count)
        songs;
      if !count = 0 then None
      else (
        for i = 0 to dim - 1 do
          sum.(i) <- sum.(i) /. float_of_int !count
        done;
        Some sum)

(** [recommend_with_seeds ~_model ~dataset ~seed_songs ~limit] computes up to
    [limit] recommendations by comparing all songs in [dataset] to the average
    feature vector of [seed_songs]. It excludes seed songs and ranks candidates
    using cosine similarity. Used by the two public recommendation functions. *)
let recommend_with_seeds ~_model ~dataset ~seed_songs ~limit =
  match average_features seed_songs with
  | None -> []
  | Some taste ->
      let all_songs = Dataset.to_list dataset in
      let seed_ids =
        List.fold_left (fun acc s -> Song.id s :: acc) [] seed_songs
      in
      let is_seed id = List.exists (fun sid -> String.equal sid id) seed_ids in
      let scored =
        List.fold_left
          (fun acc s ->
            let sid = Song.id s in
            if is_seed sid then acc
            else
              let sim = cosine_similarity taste (Song.features s) in
              (sim, s) :: acc)
          [] all_songs
      in
      let sorted =
        List.sort (fun (sim1, _) (sim2, _) -> compare sim2 sim1) scored
      in
      let rec take n lst =
        match (n, lst) with
        | 0, _ | _, [] -> []
        | n, (_, s) :: tl -> s :: take (n - 1) tl
      in
      take limit sorted

let recommend_by_songs ~model ~dataset ~seed_titles ~limit =
  let seed_songs =
    List.filter_map
      (fun title -> Dataset.find_by_song_title dataset title)
      seed_titles
  in
  recommend_with_seeds ~_model:model ~dataset ~seed_songs ~limit

let recommend_by_artists ~model ~dataset ~artists ~limit =
  let seed_songs =
    List.flatten (List.map (fun a -> Dataset.songs_by_artist dataset a) artists)
  in
  recommend_with_seeds ~_model:model ~dataset ~seed_songs ~limit
