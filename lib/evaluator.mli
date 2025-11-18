(** Evaluation and debugging utilities for clustering models. *)

type result = {
  avg_distance : float;
      (** The mean distance from each song to its assigned centroid. *)
  max_distance : float;  (** The maximum such distance over all songs. *)
  num_samples : int;  (** The total number of evaluated songs. *)
}
(** A summary of evaluation statistics computed over a dataset. *)

val evaluate : Classifier.t -> Dataset.t -> result
(** [evaluate model ds] computes summary statistics of the distances from each
    song in [ds] to the centroid assigned by [model]. *)

val debug_report : Classifier.t -> Song.t list -> string
(** [debug_report model songs] produces a multi-line string in which each line
    gives the id, title, artist, assigned cluster, and distance to centroid for
    the corresponding song in [songs]. *)
