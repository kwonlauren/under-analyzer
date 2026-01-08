{
open Parser 
exception Lexing_error of string
}

rule token = parse
  | [' ' '\t' '\r' '\n']    { token lexbuf }  
  | ['0'-'9']+ as i         { INT (int_of_string i) }
  | '('       { LPAREN }
  | ')'       { RPAREN }
  | ":="                    { COLONEQ }
  | '<'                     { LT }
  | '+'                     { PLUS }
  | '-'                     { MINUS }
  | '*'                     { STAR }
  | ';'                     { SEMI }
  | "skip"                  { SKIP }
  | "if"                    { IF }
  | "then"                  { THEN }
  | "else"                  { ELSE }
  | "while"                 { WHILE }
  | "do"                    { DO }
  | "readInt"               { READINT }
  | ['a'-'z' 'A'-'Z' '_']['a'-'z' 'A'-'Z' '0'-'9' '_']* as id { ID id }
  | eof                     { EOF }
  | _ as c                  { raise (Lexing_error (Printf.sprintf "unexpected char: %c" c)) }
