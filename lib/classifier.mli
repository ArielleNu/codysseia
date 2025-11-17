(** Classifier with k-means. *)

type t

type hyperparams = {
  k : int;  (** number of clusters *)
  max_iters : int;  (** maximum iterations of k-means *)
}
(** Hyperparameters for k-means clustering. *)

val init : hyperparams:hyperparams -> input_dim:int -> t
(** [init ~hyperparams ~input_dim] creates an untrained model with [k] clusters
    in [input_dim]-dimensional feature space.
    @raise Invalid_argument if [k <= 0] or [input_dim <= 0]. *)

val train : t -> Song.t list -> t
(** [train model songs] runs k-means on [songs] starting from the current
    centroids in [model]. Returns an updated model. *)

val cluster_id : t -> Song.t -> int
(** [cluster_id model song] returns the index of the cluster (0 .. k-1) to which
    [song] is currently assigned. *)

val centroid : t -> int -> float array
(** [centroid model cid] returns the centroid feature vector of cluster [cid].
    @raise Invalid_argument if [cid] is not a valid cluster index. *)

val distance : t -> Song.t -> int -> float
(** [distance model song cid] returns the squared Euclidean distance from [song]
    to cluster [cid]. *)

val save : t -> string -> unit
(** [save model path] serializes [model] to the file [path]. *)

val load : string -> t
(** [load path] deserializes a model previously saved by [save]. *)
