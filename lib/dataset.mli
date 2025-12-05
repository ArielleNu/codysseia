(** A dataset of songs used for training, evaluation, and recommendation. *)

type t

val of_songs : Song.t list -> t
(** [of_songs songs] creates a dataset from [songs].
    @raise Invalid_argument if [songs] is empty. *)

val size : t -> int
(** [size ds] is the number of songs in [ds]. *)

val to_list : t -> Song.t list
(** [to_list ds] returns all songs in [ds] as a list. *)

val train_val_split : val_frac:float -> t -> t * t
(** [train_val_split ~val_frac ds] splits [ds] into [(train_ds, val_ds)].
    [val_frac] must be in (0.0, 1.0). *)

val to_batches : batch_size:int -> t -> Song.t list list
(** [to_batches ~batch_size ds] splits [ds] into mini-batches of songs. Each
    batch has at most [batch_size] songs.
    @raise Invalid_argument if [batch_size <= 0]. *)

val find_by_id : t -> string -> Song.t option
(** [find_by_id ds id] is [Some s] if a song with identifier [id] exists in
    [ds], or [None] otherwise. *)

val find_by_song_title : t -> string -> Song.t option
(** [find_by_song_title ds title] returns all songs in [ds] whose primary song
    name equals [title]. *)

val songs_by_artist : t -> string -> Song.t list
(** [songs_by_artist ds artist] returns all songs in [ds] whose primary artist
    name equals [artist]. *)
