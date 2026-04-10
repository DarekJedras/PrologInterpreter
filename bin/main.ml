open PrologEngine.App

let read_file filename =
  let ic = open_in filename in
  let rec read_lines acc =
    try
      let line = input_line ic in
      read_lines (acc ^ "\n" ^ line)
    with End_of_file ->
      close_in ic;
      acc
  in
  read_lines ""

let _ =
  if Array.length Sys.argv > 1 then
    let prog = read_file Sys.argv.(1) |> parse in
    match eval prog (Base.empty) with
    | _, Some base -> print_endline "File has been loaded successfully"; run_prog base
    | _, _ -> print_endline "Cannot load data from the file!"; Base.empty
  else
    let () = print_endline "Starting with empty database!" in run_prog (Base.empty)