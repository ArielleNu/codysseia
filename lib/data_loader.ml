open Csv

exception Load_error of string

type row = (string * string) list
(** AF: A [row] represents one CSV line after parsing, implemented as a list of
    (column_name, value) pairs.

    RI:
    - Column names are stored in lowercase.
    - A row may have missing fields; missing fields appear as empty strings.
    - No duplicate column names should appear in a row. *)

type table = {
  headers : string list;
  rows : row list;
}
(** AF: A [table] represents a complete CSV: a header row and a list of parsed
    data rows.

    RI:
    - [headers] is non-empty and contains unique, lowercase column names.
    - Every row in [rows] must contain the same number of fields as [headers].
    - There are no constraints on row order. *)

let parse_float_field ~line_number field =
  try float_of_string field
  with Stdlib.Failure _ | Invalid_argument _ | Csv.Failure _ ->
    raise
      (Load_error
         (Printf.sprintf "Invalid float '%s' on line %d" field line_number))

(* Normalize feature vector so different dimensions are on comparable scales. *)
let normalize_features (arr : float array) : float array =
  let v = Array.copy arr in
  let n = Array.length v in
  (* loudness at index 6, if present *)
  if n > 6 then v.(6) <- (v.(6) +. 60.) /. 60.0;
  (* tempo at index 8, if present *)
  if n > 8 then v.(8) <- v.(8) /. 250.0;
  v

(* Helper: pad or trim a row so it matches header count *)
let normalize_row header_count row =
  let len = List.length row in
  if len = header_count then row
  else if len > header_count then List.take header_count row
  else row @ List.init (header_count - len) (fun _ -> "")

(* safe file opener to ensure the channel is closed after *)
let with_in filename f =
  let chan =
    try open_in filename
    with Sys_error msg ->
      raise (Load_error (Printf.sprintf "Cannot open '%s': %s" filename msg))
  in
  Fun.protect ~finally:(fun () -> close_in_noerr chan) (fun () -> f chan)

(* Loads the CSV file safely into a table *)
let load_csv filename : table =
  with_in filename @@ fun chan ->
  let csv =
    Csv.of_channel ~separator:',' ~strip:true ~excel_tricks:true
      ~backslash_escape:true ~fix:true chan
  in
  let raw = Csv.input_all csv in
  match raw with
  | [] -> raise (Load_error "CSV is empty or missing header row")
  | headers :: data_rows ->
      let headers = List.map String.lowercase_ascii headers in
      let header_count = List.length headers in
      let rows =
        data_rows
        (* skip empty lines *)
        |> List.filter (fun r ->
            match r with
            | [] -> false
            | xs -> List.exists (fun s -> String.trim s <> "") xs)
        |> List.map (normalize_row header_count)
        |> List.mapi (fun _idx r -> List.map2 (fun h v -> (h, v)) headers r)
      in
      { headers; rows }

(* Save table back to CSV if you ever need it *)
let save_csv (tbl : table) filename =
  let header_row = tbl.headers in
  let data_rows =
    List.map
      (fun row -> List.map (fun h -> List.assoc h row) tbl.headers)
      tbl.rows
  in
  Csv.save filename (header_row :: data_rows)

(* Filters a table based on a field = value match *)
let filter_by_field (tbl : table) ~(field : string) ~(value : string) =
  let field = String.lowercase_ascii field in
  let filtered =
    List.filter
      (fun row ->
        match List.assoc_opt field row with
        | Some v -> String.lowercase_ascii v = String.lowercase_ascii value
        | None -> false)
      tbl.rows
  in
  { tbl with rows = filtered }

(* Remove duplicates based on a set of fields *)
module StringSet = Set.Make (String)

let remove_duplicates (tbl : table) ~(keys : string list) =
  let keys = List.map String.lowercase_ascii keys in
  let seen = ref StringSet.empty in
  let rec dedupe acc = function
    | [] -> List.rev acc
    | row :: rest ->
        let signature =
          keys
          |> List.map (fun k ->
              List.assoc_opt k row |> Option.value ~default:"")
          |> String.concat "|"
        in
        if StringSet.mem signature !seen then dedupe acc rest
        else (
          seen := StringSet.add signature !seen;
          dedupe (row :: acc) rest)
  in
  { tbl with rows = dedupe [] tbl.rows }

(* Print first N rows for debugging *)
let print_table (tbl : table) ~max_rows =
  print_endline (String.concat " | " tbl.headers);
  List.iteri
    (fun i row ->
      if i < max_rows then
        let values =
          tbl.headers
          |> List.map (fun h -> List.assoc h row)
          |> String.concat " | "
        in
        print_endline values)
    tbl.rows

let extract_artist_names (s : string) : string list =
  let len = String.length s in
  let rec find_all acc i =
    if i >= len then List.rev acc
    else
      match String.index_from_opt s i '\'' with
      | None -> List.rev acc
      | Some start -> (
          match String.index_from_opt s (start + 1) '\'' with
          | None -> List.rev acc
          | Some stop ->
              let name = String.sub s (start + 1) (stop - start - 1) in
              let is_id =
                String.length name >= 15
                && String.for_all
                     (fun c -> Char.code c >= 48 && Char.code c <= 122)
                     name
              in
              if is_id then find_all acc (stop + 1)
              else find_all (name :: acc) (stop + 1))
  in
  find_all [] 0

let song_of_row ~line_number (tbl : table) (row : row) : Song.t =
  let get_field name =
    let key = String.lowercase_ascii name in
    match List.assoc_opt key row with
    | Some v -> String.trim v
    | None ->
        raise
          (Load_error
             (Printf.sprintf "Missing column '%s' on line %d" name line_number))
  in
  let id = get_field "id" in
  let title = get_field "title" in
  let raw_artist = get_field "artist" in
  let artist =
    match extract_artist_names raw_artist with
    | [] -> raw_artist
    | names -> String.concat ", " names
  in

  (* All headers except id/title/artist are treated as float features *)
  let feature_headers =
    tbl.headers
    |> List.filter (fun h -> h <> "id" && h <> "title" && h <> "artist")
  in
  if feature_headers = [] then
    raise
      (Load_error
         (Printf.sprintf
            "No feature columns on line %d (need at least one float feature)"
            line_number));

  let features =
    feature_headers
    |> List.map (fun h ->
        let v =
          match List.assoc_opt h row with
          | Some s -> String.trim s
          | None ->
              raise
                (Load_error
                   (Printf.sprintf "Missing feature column '%s' on line %d" h
                      line_number))
        in
        parse_float_field ~line_number v)
    |> Array.of_list |> normalize_features
  in
  Song.make ~id ~title ~artist ~features

let load_songs (path : string) : Song.t list =
  let tbl = load_csv path in
  (* Remove duplicates *)
  let tbl = remove_duplicates tbl ~keys:[ "id" ] in
  tbl.rows |> List.mapi (fun i row -> song_of_row ~line_number:(i + 2) tbl row)
