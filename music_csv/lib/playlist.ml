open Csv

(* One row is a mapping of column name to value *)
type row = (string * string) list

(* A playlist CSV consists of headers and rows *)
type table = {
  headers : string list;
  rows : row list;
}

(* Helper: pad or trim a row so it matches header count *)
let normalize_row header_count row =
  let len = List.length row in
  if len = header_count then row
  else if len > header_count then List.take header_count row
  else row @ List.init (header_count - len) (fun _ -> "")

(* Loads the CSV file safely *)
let load_csv filename =
  let chan = open_in filename in

  let csv =
    Csv.of_channel ~separator:',' ~strip:true ~excel_tricks:true
      ~backslash_escape:true ~fix:true chan
  in

  let raw = Csv.input_all csv in

  match raw with
  | [] -> failwith "CSV is empty"
  | headers :: data_rows ->
      let headers = List.map String.lowercase_ascii headers in
      let header_count = List.length headers in

      let rows =
        data_rows
        |> List.map (normalize_row header_count)
        |> List.map (fun r -> List.map2 (fun h v -> (h, v)) headers r)
      in

      { headers; rows }

(* Saves table information back to CSV *)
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
