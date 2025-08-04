open Ast

let rec check_rec_expr n = function
| Sum (a, b) | Product (a, b) | Comma (a, b) | Application (a, b) | Arrow (a, b) -> check_rec_expr n a || check_rec_expr n b
| FinSet l -> List.fold_left (||) false (List.map (check_rec_expr n) l)
| Func f -> check_rec_func n f
| Const _ | Cat -> false
| Var v | Typeof v -> v = n
and check_rec_func n = function
| Bar (f, g) -> check_rec_func n f || check_rec_func n g
| FVar v -> v = n
| Morph (p, f) -> check_rec_expr n p || check_rec_expr n f

let emit_ml p =
  let out = open_out (Sys.argv.(1) ^ ".ml") in
  let rec em_expr = function 
  | Const c -> (match c with
    | StrConst s -> Printf.fprintf out "\"%s\"" s
    | IntConst i -> Printf.fprintf out "%d" i
    | BoolConst b -> Printf.fprintf out "%b" b
    | Empty -> Printf.fprintf out "[]"
    | Custom c -> Printf.fprintf out "const_%s" c
    | _ -> Printf.fprintf out "(* type detected *)")
  | Var v -> Printf.fprintf out "var_%s" v
  | Comma (a, b) -> Printf.fprintf out "("; em_expr a; Printf.fprintf out "),("; em_expr  b; Printf.fprintf out ")"
  | Func f -> em_func f
  | Application (f, e) -> Printf.fprintf out "("; em_expr f; Printf.fprintf out ")("; em_expr  e; Printf.fprintf out ")" 
  | _ -> Printf.fprintf out "(* type detected *)" 
  and em_func = function 
  | FVar v -> Printf.fprintf out "%s" v
  | Bar (a, b) -> Printf.fprintf out "("; em_func a; Printf.fprintf out ")|("; em_func  b; Printf.fprintf out ")"
  | Morph (p, e) -> Printf.fprintf out "fun("; em_expr p; Printf.fprintf out ")->("; em_expr e; Printf.fprintf out ")" in
  let rec emit_decl = function
  | Module m -> Printf.fprintf out "module mod_%s = \n" m.mname;
    List.iter emit_decl m.l;
    Printf.fprintf out "\n" 
  | Function d -> 
    Printf.fprintf out "let%s var_%s = \n" (if check_rec_expr d.name d.e then " rec" else "") d.name;
    (match d.t with
    | Cat -> ()
    | _ -> em_expr d.e);
    Printf.fprintf out "\n"
  | Constant c -> 
    Printf.fprintf out "type const_%s = Const_%s \n\n" c.cname c.cname in
  List.iter emit_decl p.l
  
let emit_expr_code out c =
  let rec em_expr = function 
  | Cat -> Printf.fprintf out "cat"
  | Const c -> (match c with
    | StrConst s -> Printf.fprintf out "\"%s\"" s
    | IntConst i -> Printf.fprintf out "%d" i
    | BoolConst b -> Printf.fprintf out "%b" b
    | Empty -> Printf.fprintf out "[]"
    | IntType -> Printf.fprintf out "int"
    | BoolType -> Printf.fprintf out "bool"
    | StrType -> Printf.fprintf out "str"
    | Custom c -> Printf.fprintf out "const %s" c)
  | Var v -> Printf.fprintf out "%s" v
  | Comma (a, b) -> Printf.fprintf out "("; em_expr a; Printf.fprintf out "),("; em_expr  b; Printf.fprintf out ")"
  | Func f -> em_func f
  | Application (f, e) -> Printf.fprintf out "("; em_expr f; Printf.fprintf out ")("; em_expr  e; Printf.fprintf out ")" 
  | Sum (a, b) -> Printf.fprintf out "("; em_expr a; Printf.fprintf out ")+("; em_expr  b; Printf.fprintf out ")" 
  | Product (a, b) -> Printf.fprintf out "("; em_expr a; Printf.fprintf out ")*("; em_expr  b; Printf.fprintf out ")" 
  | Arrow (a, b) -> Printf.fprintf out "("; em_expr a; Printf.fprintf out ")->("; em_expr  b; Printf.fprintf out ")"
  | Typeof v -> Printf.fprintf out "__typeof__ %s" v 
  | FinSet l -> Printf.fprintf out "{"; List.iter (fun e -> em_expr e; Printf.fprintf out "; ") l; Printf.fprintf out "}"
  and em_func = function  
  | FVar v -> Printf.fprintf out "%s" v
  | Bar (a, b) -> Printf.fprintf out "("; em_func a; Printf.fprintf out ")|("; em_func  b; Printf.fprintf out ")"
  | Morph (p, e) -> Printf.fprintf out "("; em_expr p; Printf.fprintf out ")=>("; em_expr e; Printf.fprintf out ")" in
  em_expr c