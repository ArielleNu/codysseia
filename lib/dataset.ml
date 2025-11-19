(** AF: [t] represents a finite collection of songs stored in an array. RI:
    [songs] is non-empty. *)

type t = { songs : Song.t array }

let of_songs songs =
  match songs with
  | [] -> invalid_arg "Error: empty song list"
  | _ ->
      let arr = Array.of_list songs in
      { songs = arr }

let size ds = Array.length ds.songs
let to_list ds = Array.to_list ds.songs

let shuffle_array arr =
  let n = Array.length arr in
  for i = n - 1 downto 1 do
    let j = Random.int (i + 1) in
    let tmp = arr.(i) in
    arr.(i) <- arr.(j);
    arr.(j) <- tmp
  done

let train_val_split ~val_frac ds =
  if val_frac <= 0.0 || val_frac >= 1.0 then
    invalid_arg "Error: val_frac must be in (0,1)";
  let n = size ds in
  let indices = Array.init n (fun i -> i) in
  shuffle_array indices;
  let val_count = int_of_float (float_of_int n *. val_frac) in
  let val_count = max 1 (min (n - 1) val_count) in
  let train_count = n - val_count in
  let train_songs =
    Array.init train_count (fun i ->
        let idx = indices.(i) in
        ds.songs.(idx))
  in
  let val_songs =
    Array.init val_count (fun i ->
        let idx = indices.(train_count + i) in
        ds.songs.(idx))
  in
  ({ songs = train_songs }, { songs = val_songs })

let to_batches ~batch_size ds =
  if batch_size <= 0 then
    invalid_arg "Error: the size of the batch must be greater than zero";
  let rec build_batches acc current current_size idx =
    if idx = size ds then
      if current = [] then List.rev acc else List.rev (List.rev current :: acc)
    else if current_size = batch_size then
      build_batches (List.rev current :: acc) [] 0 idx
    else
      let song = ds.songs.(idx) in
      build_batches acc (song :: current) (current_size + 1) (idx + 1)
  in
  build_batches [] [] 0 0

let find_by_id ds wanted_id =
  let rec search i =
    if i = size ds then None
    else
      let s = ds.songs.(i) in
      if String.equal (Song.id s) wanted_id then Some s else search (i + 1)
  in
  search 0

let songs_by_artist ds artist_name =
  let query = String.lowercase_ascii artist_name in
  let acc = ref [] in
  for i = 0 to size ds - 1 do
    let s = ds.songs.(i) in
    if String.lowercase_ascii (Song.artist s) = query then acc := s :: !acc
  done;
  List.rev !acc
