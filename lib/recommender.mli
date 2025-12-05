(** Recommendation utilities based on song similarity. *)

val recommend_by_songs :
  model:Classifier.t ->
  dataset:Dataset.t ->
  seed_titles:string list ->
  limit:int ->
  Song.t list
(** [recommend_by_songs ~model ~dataset ~seed_titles ~limit] returns up to
    [limit] songs from [dataset] that are most similar to the songs with
    identifiers [seed_ids], excluding the seeds themselves. *)

val recommend_by_artists :
  model:Classifier.t ->
  dataset:Dataset.t ->
  artists:string list ->
  limit:int ->
  Song.t list
(** [recommend_by_artists ~model ~dataset ~artists ~limit] returns up to [limit]
    songs from [dataset] that are most similar to the songs by the given
    [artists], excluding those seed songs. *)
