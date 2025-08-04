open Ast

exception TypeError
exception Fail of (unit -> unit)
let emit = Emiter.emit_expr_code
let check b s = if not b then raise (Fail (fun () -> prerr_endline s))
let ctx = Hashtbl.create 1 
let rm = Stack.create ()
let ctxc = Hashtbl.create 1
let match_type c t =
  Hashtbl.find ctx c = t
let get c =
  Hashtbl.find ctx c
let getc c =
  Hashtbl.find ctxc c
let enter_scope s =
  Printf.printf "%d enter scope %s\n" (Stack.length rm) s;
  Stack.push [] rm
let add_code e f =
  assert (not (Hashtbl.mem ctxc e));
  Printf.printf "adding code for %a = %a\n" emit e emit f;
  Hashtbl.add ctxc e f;
  Stack.push (e::Stack.pop rm) rm
let add_type e t =
  assert (not (Hashtbl.mem ctx e));
  Printf.printf "adding type for %a: %a\n" emit e emit t;
  Hashtbl.add ctx e t;
  Stack.push (e::Stack.pop rm) rm
let exit_scope s =
  Printf.printf "%d exit scope %s\n" (Stack.length rm - 1) s;
  List.iter (fun e -> 
    (if Hashtbl.mem ctx e then (Hashtbl.remove ctx e; Printf.printf "removing type for %a\n" emit e));
    if Hashtbl.mem ctxc e then Hashtbl.remove ctxc e ) (Stack.pop rm)
let dump_mem () =
  Hashtbl.iter (fun e t -> Printf.eprintf "%a : %a\n" emit e emit t) ctx;
  prerr_newline ();
  Hashtbl.iter (fun e t -> Printf.eprintf "%a = %a\n" emit e emit t) ctxc
let eq_tbl = Hashtbl.create 1
let inc_tbl = Hashtbl.create 1
let rec eq a b =
  match Hashtbl.find_opt eq_tbl (a, b) with
  | Some x ->  x
  | None ->
    let x =  match a, b with
    | Cat, Cat -> true
    | Var x, Var y when x = y -> true
    | Product (a, b), Product (c, d) | Arrow (a, b), Arrow (c, d) -> eq a c && eq b d
    | Sum (a, b), Sum (c, d) -> (eq a c && eq b d) || (eq b c && eq a d)
    | Var v, t | t, Var v -> (try let vv = getc (Var v) in eq vv t with Not_found -> false)
    | Comma (a, b), Comma (c, d) -> eq a c && eq b d 
    | Typeof x, t | t, Typeof x -> (try 
        let tx = get (Var x) in 
        if tx = Typeof x then Hashtbl.replace ctx (Var x) t
        else check (eq tx t) "trying to assign multiple types to same var"; true
      with Not_found -> add_type (Var x) t; true)
    | Const a, Const b -> check (is_type (Const a) && is_type (Const b)) "type eq called on non-type expressions"; a = b
    | FinSet l, FinSet m -> List.for_all (fun x -> List.exists (fun y -> eq x y) m) l && List.for_all (fun x -> List.exists (fun y -> inc x y) l) m
    | Application (f, a), Application (g, b) when eq f g && eq a b -> true
    | Application (f, e), t | t, Application (f, e) -> (match f with Func f -> enter_scope "eq need eval"; let b =  eq t (eval f e) in exit_scope "eq need eval"; b | _ -> raise (Fail (fun () -> prerr_endline "unreachable error <eq-Application>")))
    | _ -> (* Printf.printf "last equal on %a, %a" emit a emit b; *) a = b in
    Hashtbl.add eq_tbl (a, b) x;
    x
and inc a b =
  match Hashtbl.find_opt inc_tbl (a, b) with
  | Some x ->  x
  | None ->
    let x =  match a, b with
    | Cat, Cat -> true
    | Var x, Var y when x = y -> true
    | Product (a, b), Product (c, d) | Arrow (a, b), Arrow (c, d) -> inc a c && inc b d
    | Sum (a, b), Sum (c, d) -> (eq a c && eq b d) || (eq b c && eq a d)
    | a, Sum (b, c) -> inc a b || inc a c
    | Var v, t  -> (try let vv = getc (Var v) in inc vv t with Not_found -> add_code (Var v) t; true)
    | t, Var v  -> (try let vv = getc (Var v) in inc t vv with Not_found -> add_code (Var v) t; true)
    | FinSet l, FinSet m -> List.for_all (fun x -> List.exists (fun y -> (=) x y) m) l
    | Typeof x, t | t, Typeof x -> (try 
        let tx = get (Var x) in 
        if tx = Typeof x then ()
        else check (eq tx t) "trying to assign multiple types to same var"; true
      with Not_found -> add_type (Var x) t; true)
    | Const a, Const b -> check (is_type (Const a) && is_type (Const b)) "type inc called on non-type expressions"; a = b
    | Application (f, a), Application (g, b) when eq f g && eq a b -> true
    | Application (f, e), t | t, Application (f, e) -> (match f with Func f -> enter_scope "inc need eval"; let b =  inc t (eval f e) in exit_scope "inc need eval"; b | _ -> raise (Fail (fun () -> prerr_endline "unreachable error <eq-Application>")))
    | _ -> raise (Fail (fun () -> Printf.printf "cannot conclude on inc %a    %a\n" emit a emit b)) in
    Hashtbl.add inc_tbl (a, b) x;
    x
and match_arg a e added = match a, e with
| Var v, e -> if (Hashtbl.mem ctx (Var v)) then raise (Fail (fun () -> Printf.eprintf"trying to declare %s as an argument when it is already in context\n" v)); 
    add_code (Var v) e; add_type (Var v) (typeof_expr e); added := Var v::!added
| x, FinSet l -> check (List.exists (fun y -> (=) x y) l) "trying match_arg on a finset, but the value isnt a variable or cotained in the set"
| c, Application (Func f, e) -> enter_scope "match_arg need eval"; match_arg c (eval f e) added; exit_scope "match_arg need eval"
| Comma (aa, ab), Comma (ea, eb) -> match_arg aa ea added; match_arg ab eb added
| Cat, Cat -> ()
| Const ac, Const ec -> (match ac, ec with
  | IntType, IntType | StrType, StrType | BoolType, BoolType | Empty, Empty -> ()
  | BoolConst a, BoolConst b when a = b -> ()
  | StrConst a, StrConst b when a = b -> ()
  | IntConst a, IntConst b when a = b -> ()
  | _ -> raise (Fail (fun () -> Printf.eprintf "cannot match %a and %a\n" emit (Const ac) emit (Const ec)))
   )
| _ -> raise (Fail (fun () -> Printf.eprintf "cannot match %a and %a\n" emit a emit e))
and match_arg_type a t added = match a, t with
| Var v, e -> if (Hashtbl.mem ctx (Var v)) then raise (Fail (fun () -> Printf.eprintf"trying to declare %s as an argument when it is already in context\n" v)); 
  add_type (Var v) e; added := Var v::!added
| x, FinSet l -> check (List.exists (fun y -> (=) x y) l) "trying match_arg_type on a finset, but the value isnt a variable or cotained in the set"
| c, Application (Func f, e) ->  match_arg_type c (eval f e) added; 
| Comma (aa, ab), Product (ea, eb) -> match_arg_type aa ea added; match_arg_type ab eb added
| Cat, Cat -> ()
| Const ac, e -> (match ac, e with
  | IntType, Cat | StrType, Cat | BoolType, Cat | Empty, Cat -> ()
  | BoolConst _, Const BoolType | StrConst _, Const StrType | IntConst _, Const IntType -> ()
  | _ -> raise (Fail (fun () -> Printf.eprintf "cannot match types %a and %a\n" emit (Const ac) emit e))
   )
| _ -> raise (Fail (fun () -> Printf.eprintf "cannot match types %a and %a\n" emit a emit t))
and eval x e = match x with 
| Morph (s, ff) -> enter_scope "eval"; enter_scope "eval - checktype"; check_type e (match typeof_func x with Arrow (t, _) -> t | _ -> raise (Fail (fun () -> prerr_endline "unreachable error <eval>"))); exit_scope "eval - checktype";
  let added = ref [] in match_arg s e added; let r = List.fold_left (fun a b -> rewrite_expr a b (try getc b with Not_found -> raise (Fail (fun () -> prerr_endline "unreachable exception <eval>")))) ff !added in 
  exit_scope "eval"; Printf.printf "eval %a %a to %a\n" emit (Func x) emit e emit r; r
| Bar (f, g) -> (try eval f e with Fail _ -> eval g e)
| FVar v -> eval (match try getc (Var v) with Not_found -> raise (Fail (fun () -> Printf.eprintf "cant findFVar %s\n" v)) with 
  Func f -> f | _ -> raise (Fail (fun () -> Printf.eprintf "var %s should refer to a function.\n" v))) e
and is_type e =  
  try eq Cat (get e) with Not_found ->
  try is_type (getc e) with Not_found ->
  match e with
  | Cat | Typeof _ | FinSet _ -> true
  | Var v -> add_type (Var v) Cat; true
  | Product (a, b) | Sum (a, b) | Arrow (a, b) -> is_type a && is_type b
  | Const c -> (match c with 
    | StrConst _ | IntConst _ | BoolConst _ | Custom _ -> false
    | Empty | StrType | IntType | BoolType  -> true)
  | Comma _ | Func _ -> false
(*   | Var s -> raise (Fail (fun () -> Printf.eprintf "can't verify if variable %s is type, it probably wasn't declared\n" s)) *)
  | Application (Func f, _) -> (match f with
    | Morph (_, e) -> is_type e
    | Bar (f, g) -> is_type (Application (Func f, Cat)) && is_type (Application (Func g, Cat))
    | FVar v -> is_type (try get (Var v) with Not_found -> raise (Fail (fun () -> Printf.eprintf "couldnt find FVar %s\n" v))))
  | Application (_, _) -> raise (Fail (fun () -> prerr_string "application to a non func"))
and check_type c t = 
  Printf.printf "checking expr %a type %a\n" emit c emit t;
  try if inc (get c) t then Printf.printf "found eq\n" else  (* make that iunclude *)
    raise (Fail (fun () -> Printf.eprintf "%a should be included in %a\n" emit (get c) emit t))
  with Not_found -> ((match c, t with
  | e, Const Empty -> raise (Fail (fun () -> Printf.eprintf "[] has no value, yet %a should be of type []" emit e))
  (* Bar, Sum *)
  | e, FinSet l -> if List.for_all (fun x -> not (eq e x)) l then 
    raise (Fail (fun () -> Printf.eprintf "cannot find %a among %a" emit e emit (FinSet l)))
  | e, Cat -> if is_type e then () else raise (Fail (fun () -> Printf.eprintf "%a shoud be of type %a. it isn't recognized by classic reduction\n" emit c emit t))
  | e, Sum (a, b) when eq a b -> check_type e a
  | c, Sum (a, b) -> (try check_type c a with Fail _ -> check_type c b)
  | Application (f, c), t -> 
    check_type f (Arrow (typeof_expr c, t))
  | c, Application (Func f, e) -> check_type c (eval f e)
  | Var vs, Typeof ts when vs = ts -> () 
  | c, Typeof v -> (try let tv = get (Var v) in check_type c tv 
    with Not_found -> add_type (Var v) (typeof_expr c))
  | Const s, t -> (match s, t with 
    | StrConst _, Const StrType | IntConst _, Const IntType | BoolConst _, Const BoolType -> ()
    | StrType, Cat | IntType, Cat | BoolType, Cat | Empty, Cat -> ()
    | _ -> raise (Fail (fun  () -> Printf.eprintf "const %a shoud be of type %a\n" emit (Const s) emit t)))
  | Var s, t -> (match Hashtbl.find_opt ctx (Var s) with (* maybe add when var doesnt exist *)
    | None -> (* raise (Fail (fun () -> Printf.eprintf "cant find type for variable %s, it probably wasn't declared\n" s)) *)
      add_type (Var s) t
    | Some ts -> if eq ts t then () else raise (Fail (fun () -> Printf.eprintf "typeerror : %s should be of type %a but %a was found\n" s emit  t emit ts)))
  | Comma (a, b), Product (ta, tb) -> check_type a ta; check_type b tb
  | Func (Morph (p, cf)), Arrow (tp, tcf) -> 
    enter_scope "check_type-morph need args";
    match_arg_type p tp (ref []); check_type cf tcf; 
  exit_scope "check_type-morph need args"
  | Func f, Arrow (Application (Func g, e), t) -> enter_scope "check_type need eval"; check_type (Func f) (Arrow (eval g e, t)); exit_scope "check_type need eval"
  | Func f, Arrow (t, Application (Func g, e)) -> enter_scope "check_type need eval"; check_type (Func f) (Arrow (t, eval g e)); exit_scope "check_type need eval"
  | Func (Bar (f, g)), Arrow (Sum (a, b), Sum (c, d)) -> check_type (Func f) (Arrow (a, c)); check_type (Func g) (Arrow (b, d))
  | Func (FVar v), t -> check_type (Var v) t
  | _ -> raise (Fail (fun () -> Printf.eprintf "%a shoud be of type %a. it isn't recognized by classic reduction\n" emit c emit t)));
  if not (Hashtbl.mem ctx c) then add_type c t)
and typeof_expr e = 
  try get e
  with Not_found -> (let t = (match e with
  |  Const c -> (match c with
    | StrConst _ -> Const StrType
    | IntConst _ -> Const IntType
    | BoolConst _ -> Const BoolType
    | Empty -> Cat
    | _ -> Cat)
  | Var v -> (try get (Var v) with Not_found -> Typeof v)
  | Comma (a, b) -> Product (typeof_expr a, typeof_expr b)
  | Func f -> typeof_func f
  | Application (f, p) -> (match typeof_expr f with 
    | Arrow (a, b) -> check_type p a; b
    | x -> raise (Fail (fun  () -> Printf.eprintf "trying to apply %a. it should be an arrow type, but %a was found\n" emit f emit x)))
  | _ -> Cat) in
    add_type e t; t
  )
and typeof_func = function
| Morph (p, e) -> enter_scope "typeof morph";
  let tp = typeof_expr p in
  let te = typeof_expr e in
  exit_scope "typeof morph"; Arrow (tp, te)
| Bar (f, g) -> (match typeof_func f, typeof_func g with | Arrow (a, b), Arrow (c, d) -> Arrow (Sum (a, c), Sum (b, d)) | _ -> raise (Fail (fun () -> prerr_endline "unreachable error <typeof_func>")))
| FVar v -> (try get (Var v) with Not_found -> Typeof v)
and rewrite_expr f p e = 
  (* Printf.printf "rewriting %a %a %a" emit f emit p emit e; *)
  let x = if eq f p then e 
  else match f with
| Cat -> Cat
| Const c -> Const c
| Var v -> Var v
| Typeof v -> typeof_expr (rewrite_expr (Var v) p e)
| Product (a, b) -> Product (rewrite_expr a p e, rewrite_expr b p e)
| Sum (a, b) -> Sum (rewrite_expr a p e, rewrite_expr b p e)
| Arrow (a, b) -> Arrow (rewrite_expr a p e, rewrite_expr b p e)
| Comma (a, b) -> Comma (rewrite_expr a p e, rewrite_expr b p e)
| Func f -> Func (rewrite_func f p e)
| Application (a, b) -> Application (rewrite_expr a p e, rewrite_expr b p e)
| FinSet l -> FinSet (List.map (fun f -> rewrite_expr f p e) l) in
  (* Printf.printf " to %a\n" emit x; *) x
and rewrite_func f p e = match f with
| FVar v -> if eq p (Var v) then (match e with Func f -> f | _ -> raise (Fail (fun () -> prerr_endline "unreachable error <rewrite_func>"))) else FVar v
| Bar (f, g) -> Bar (rewrite_func f p e, rewrite_func g p e)
| Morph (s, ff) -> Morph (rewrite_expr s p e, rewrite_expr ff p e)

let rec simplify_expr e = match e with
| Cat -> Cat
| Product (a, b) -> Product (simplify_expr a, simplify_expr b)
| Sum (a, b) -> Sum (simplify_expr a, simplify_expr b)
| Arrow (a, b) -> Arrow (simplify_expr a, simplify_expr b)
| Const c -> Const c
| Var v -> if Hashtbl.mem ctx (Const (Custom  v)) then Const (Custom v) else Var v
| Typeof x -> Typeof x
| FinSet l -> FinSet (List.map simplify_expr l)
| Comma (a, b) -> Comma (simplify_expr a, simplify_expr b)
| Func f -> Func (simplify_func f)
| Application (Var v, e) -> Application (Func (FVar v), simplify_expr e)
| Application (f, e) -> Application (simplify_expr f, simplify_expr e)
and simplify_func f = match f with
| Bar (f, g) -> Bar (simplify_func f, simplify_func g)
| Morph (p, e) -> Morph (simplify_expr p, simplify_expr e)
| FVar v -> FVar v 
 
let rec check_decl = function
| Module m -> 
  enter_scope ("module "^m.mname);
  List.iter (function 
    | Constant c -> Hashtbl.add ctx (Const (Custom c.cname)) (FinSet [Const (Custom c.cname)]); Hashtbl.add ctxc (Var c.cname) (Const (Custom c.cname))
    | _ -> ()) m.l;
  let l = List.map (function 
    | Function d -> Function {name = d.name; p =  List.map (fun (n, p) -> (n, simplify_expr p)) d.p; t = simplify_expr d.t; e = simplify_expr d.e}
    | x -> x) m.l in
  List.iter (function 
    | Function d -> Hashtbl.add ctx (Var d.name) d.t; Hashtbl.add ctxc (Var d.name) d.e 
    | _ -> ()) l;
  List.iter check_decl l;
  exit_scope ("module "^m.mname);
| Function f ->
  enter_scope ("decl "^f.name);
  let d = {name = f.name; p =  List.map (fun (n, p) -> (n, simplify_expr p)) f.p; t = simplify_expr f.t; e = simplify_expr f.e} in
  List.iter (fun (v, t) -> check (is_type t) "a param type is not of type cat"; Hashtbl.add ctx (Var v) t) d.p;
  check (is_type d.t) "a declaration type is not of type cat"; check_type d.e d.t;
  exit_scope ("decl "^f.name);
| Constant _ -> ()

let ragequit () =
  dump_mem (); raise TypeError 
let check_prog p =
  try check_decl (Module p); p
  with Fail f -> Printf.printf "%!"; f (); ragequit ()
  | Not_found -> Printf.printf "%!"; prerr_endline "tried to read a variable that wasn't seen yet and wasnt caught"; ragequit ()