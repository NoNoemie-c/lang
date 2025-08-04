
let () = 
  open_in Sys.argv.(1) |>
  Lexing.from_channel |>
  Parser.prog Lexer.read |>
  (fun m -> Ast.print_decl "" (Ast.Module m); m) |>
  Typechecker.check_prog |>
  Emiter.emit_ml
(* parse into ast then compile typecode then typecheck exec code then ewrite only exec code in Ocaml *)
