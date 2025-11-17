(** Representation of a single song in the dataset. *)

type t

val make :
  id:string -> title:string -> artist:string -> features:float array -> t
(** [make id title artist features] creates a song.
    @param id unique song identifier
    @param title song title.
    @param artist primary artist name.
    @param features numeric feature vector used by the model.
    @raise Invalid_argument if [features] is empty. *)

val features : t -> float array
(** [features s] is the numeric feature vector of [s]. *)

val id : t -> string
(** [id s] is the unique identifier of [s]. *)

val title : t -> string
(** [title s] is the song title. *)

val artist : t -> string
(** [artist s] is the primary artist name. *)
