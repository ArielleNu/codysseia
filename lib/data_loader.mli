open Csv

exception Load_error of string
(** Exception raised when a CSV or song-loading operation fails. *)

type row = (string * string) list
(** A row in the CSV represented as a mapping from column name to value. *)

type table = {
  headers : string list;
  rows : row list;
}
(** A loaded CSV table: headers and row data. *)

val parse_float_field : line_number:int -> string -> float
(** [parse_float_field ~line_number s] parses [s] into a float. Raises
    [Load_error] if [s] is not a valid float representation. *)

val normalize_features : float array -> float array
(** Normalize a feature vector (loudness at index 6 and tempo at index 8 if
    present). *)

val normalize_row : int -> string list -> string list
(** [normalize_row header_count row] pads or trims [row] to match [header_count]
    fields. *)

val load_csv : string -> table
(** Load a CSV file from disk into a [table]. Raises [Load_error] on file errors
    or malformed CSV. *)

val save_csv : table -> string -> unit
(** Save a [table] into a CSV file. *)

val filter_by_field : table -> field:string -> value:string -> table
(** Filter rows where [field] matches [value] (case-insensitive). *)

val remove_duplicates : table -> keys:string list -> table
(** Remove duplicate rows based on the provided key fields. *)

val print_table : table -> max_rows:int -> unit
(** Pretty-print the first [max_rows] rows of the table. *)

val extract_artist_names : string -> string list
(** Extract human artist names from a raw JSON-like Spotify artist string.
    Filters out ID-like entries such as 'spotify:artist:...' or long IDs. *)

val song_of_row : line_number:int -> table -> row -> Song.t
(** Convert a CSV row into a [Song.t]. Raises [Load_error] if required columns
    are missing or if a feature field fails to parse as float. *)

val load_songs : string -> Song.t list
(** Load songs from a CSV file, remove duplicates by ID, and convert rows to
    [Song.t]. *)
