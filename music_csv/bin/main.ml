open Music_csv
open Playlist

let () =
  if Array.length Sys.argv < 3 then begin
    Printf.printf
      "Usage:\n\
       %s <csv-file> <command> [args]\n\n\
       Commands:\n\
       print N                         Print first N rows\n\
       filter <field> <value> <out>    Filter rows and save\n\
       dedupe <field1> ... <out>       Remove duplicates using fields\n"
      Sys.argv.(0);
    exit 1
  end;

  let csv_file = Sys.argv.(1) in
  let cmd = Sys.argv.(2) in
  let tbl = load_csv csv_file in

  match cmd with
  | "print" ->
      if Array.length Sys.argv < 4 then failwith "Missing row count";
      let n = int_of_string Sys.argv.(3) in
      print_table tbl ~max_rows:n
  | "filter" ->
      if Array.length Sys.argv < 6 then
        failwith "Usage: filter <field> <value> <out>";
      let field = Sys.argv.(3) in
      let value = Sys.argv.(4) in
      let out = Sys.argv.(5) in
      let filtered = filter_by_field tbl ~field ~value in
      save_csv filtered out;
      Printf.printf "Saved filtered CSV to %s\n" out
  | "dedupe" ->
      if Array.length Sys.argv < 5 then
        failwith "Usage: dedupe <field1> <field2> ... <out>";
      let args = Array.to_list Sys.argv in
      let fields = List.tl (List.tl (List.tl args)) in
      let out = List.hd (List.rev fields) in
      let keys = List.rev (List.tl (List.rev fields)) in
      let cleaned = remove_duplicates tbl ~keys in
      save_csv cleaned out;
      Printf.printf "Saved deduplicated CSV to %s\n" out
  | _ -> failwith ("Unknown command: " ^ cmd)
