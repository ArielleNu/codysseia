(** AF: A value of type [t] represents a single track with an identifier, title,
    artist, and numeric feature vector.

    RI: [features] must be non-empty. *)

type t = {
  id : string;
  title : string;
  artist : string;
  features : float array;
}

let make ~id ~title ~artist ~features =
  if Array.length features = 0 then
    invalid_arg "Error for song.make: features must be non-empty";
  { id; title; artist; features }

let features s = s.features
let id s = s.id
let title s = s.title
let artist s = s.artist
