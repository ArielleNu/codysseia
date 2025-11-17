(** Training loop for classifier model. *)

type stats = {
  within_cluster_variance : float;
  num_clusters : int;
}

val train_model :
  hyperparams:Classifier.hyperparams -> Dataset.t -> Classifier.t * stats
(** [train_model ~hyperparams dataset] trains a classifier on [dataset] using
    k-means with the given [hyperparams]. Returns the trained model and summary
    statistics. *)
