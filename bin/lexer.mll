{
  open Parser

  let remove_fst s =
    String.sub s 1 (String.length s - 1)
}

let white = [' ' '\t' '\n']+ 
let digit = ['0'-'9']
let int = '-'? digit+
let letter = ['a'-'z' 'A'-'Z']
let char = letter | digit | '_' 
let all = char | white
let comment = ("/*" ([^'*'] | '*'[^'/'])* "*/") | ("//" [^'\n']* '\n')
let id = ('_' | letter) char*

rule read =
  parse
  | white { read lexbuf }
  | comment { read lexbuf }
  | "true" { TRUE }
  | "false" { FALSE }
  | "(" { LPAREN }
  | ")" { RPAREN }
  | "let" { LET }
  | "module" { MODULE }
  | "const" { CONST }
  | "proj" { PROJ }
  | "," { COMMA }
  | ":" { COLON }
  | ":=" { COLONEQ }
  | "=>" { RDARROW }
  | "|" { BAR }
  | "*" { STAR }
  | "+" { PLUS }
  | "." { DOT }
  | "->" { RARROW }
  | "{" { LCBRACKETS }
  | "}" { RCBRACKETS }
  | "<" { LTHAN }
  | ">" { GTHAN }
  | "cat" { CAT }
  | "int" { INT_TYPE }
  | "bool" { BOOL_TYPE }
  | "[]" { EMPTY }
(*   | "" { SUBSET }
  | "if" { IF }
  | "then" { THEN }
  | "else" { ELSE } *)
  | "'" id { IDF (remove_fst (Lexing.lexeme lexbuf)) }
  | int { INT (int_of_string (Lexing.lexeme lexbuf)) }
  | id { ID (Lexing.lexeme lexbuf) }
  | "\"" all "\"" { STRING (Lexing.lexeme lexbuf) }
  | eof { EOF }
  | _ as c { failwith (Printf.sprintf "unexpected character: %C" c) }