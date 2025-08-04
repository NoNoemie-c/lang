
type const =
| StrConst of string
| IntConst of int
| BoolConst of bool
| Empty
| StrType
| IntType
| BoolType
| Custom of string

type func =
| Bar of func * func
| Morph of expr * expr 
| FVar of string
and expr =
| Cat
| Product of expr * expr
| Sum of expr * expr
| Arrow of expr * expr
| Const of const
| Var of string
| Typeof of string
| FinSet of expr list
| Comma of expr * expr
| Func of func
| Application of expr * expr

type param = string * expr

type declfunc = {name: string; p: param list; t: expr; e: expr}
and declmod = {mname: string; l: decl list}
and declconst = { cname: string }
and decl = 
| Function of declfunc
| Module of declmod
| Constant of declconst


let str_of_const = function
| StrConst s -> "\"" ^ s ^ "\""
| IntConst i -> string_of_int i
| BoolConst b -> if b then "true" else "false"
| Empty -> "[]"
| StrType -> "StrType"
| IntType -> "IntType"
| BoolType -> "BoolType"
| Custom c -> "const " ^ c

let rec print_expr w = function
| Cat -> Printf.printf "%sCat\n" w;
| Product (a, b) -> Printf.printf "%sProduct\n" w; print_expr (w^" ") a; print_expr (w^" ") b
| Sum (a, b) -> Printf.printf "%sSum\n" w; print_expr (w^" ") a; print_expr (w^" ") b
| Arrow (a, b) -> Printf.printf "%sArrow\n" w; print_expr (w^" ") a; print_expr (w^" ") b
| Const c -> Printf.printf "%sConst %s\n" w (str_of_const c)
| Var v -> Printf.printf "%sVar %s\n" w v
| Typeof v -> Printf.printf "%sTypeof %s\n" w v
| Comma (a, b) -> Printf.printf "%sComma\n" w; print_expr (w^" ") a; print_expr (w^" ") b
| Func f -> Printf.printf "%sFunc\n" w; print_func (w^" ") f
| Application (a, b) -> Printf.printf "%sApplication\n" w; print_expr (w^" ") a; print_expr (w^" ") b
| FinSet l -> Printf.printf "%sFinSet\n" w; List.iter (fun e -> print_expr (w^" ") e) l
and print_func w = function 
| FVar s -> Printf.printf "%sFVar %s\n" w s
| Bar (a, b) -> Printf.printf "%sBar\n" w; print_func (w^" ") a; print_func (w^" ") b
| Morph (s, e) -> Printf.printf "%sMorph\n" w; print_expr (w^" ") s; print_expr (w^" ") e

let print_param w (v, t) = 
  Printf.printf "%s%s:\n" w v;
  print_expr (w^" ") t
let rec print_decl w d = match d with
| Function d ->
  Printf.printf "%sDecl %s \n" w d.name;
  List.iter (print_param (w^" ")) d.p;
  print_expr (w^" ") d.t;
  print_expr (w^" ") d.e;
  print_newline ()
| Module m ->
  Printf.printf "%sModule %s \n" w m.mname;
  List.iter (print_decl (w^"   ")) m.l;
  print_newline ()
| Constant c ->
  Printf.printf "%sConstant %s \n\n" w c.cname;