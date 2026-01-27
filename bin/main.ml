let parse (s : string) : Syntax.Cmd.t =
  let lexbuf = Lexing.from_string s in
  Parser.prog Lexer.token lexbuf

let read_file (filename : string) : string =
  let ic = open_in filename in
  let len = in_channel_length ic in
  let content = really_input_string ic len in
  close_in ic;
  content

let () =
  if Array.length Sys.argv < 2 then (
    prerr_endline "Usage: dune exec uanalyzer <input.txt>";
    exit 1);

  let filename = Sys.argv.(1) in
  try
    let content = read_file filename in
    let ast = parse content in
    print_endline "✅ Parsed successfully!";
    print_endline "────────────────────────";
    print_endline (Syntax.Cmd.string_of_t ast);
    print_endline "────────────────────────";
    print_endline (Dom.ASem_Set.string_of_t (Analyzer.antp_cmd ast));
    print_endline "────────────────────────"
  with
  | Sys_error msg -> Printf.eprintf "❌ File error: %s\n" msg
  | Lexer.Lexing_error msg -> Printf.eprintf "❌ Lexer error: %s\n" msg
  | Parser.Error -> prerr_endline "❌ Syntax error"
