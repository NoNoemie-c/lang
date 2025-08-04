%{
    open Ast
%}

%token COLON
%token COLONEQ
%token LPAREN
%token RPAREN
%token LTHAN
%token GTHAN
%token LET
%token MODULE
%token CONST
%token PROJ
%token DOT

%token <int> INT
%token <string> STRING
%token <string> ID
%token <string> IDF
%token TRUE
%token FALSE
%token EMPTY
%token COMMA
%token RDARROW
%token BAR
/* %token IF
%token THEN
%token ELSE */

%token STAR
%token RARROW
%token PLUS
%token CAT
%token INT_TYPE
%token BOOL_TYPE
%token LCBRACKETS
%token RCBRACKETS

%token EOF

// %nonassoc ELSE

%left BAR
%right RDARROW
%right COMMA

%right PLUS
%right RARROW
%right STAR


// priorite : <keyword debut de ligne> / := | application| operateurs | , | => 

%start <Ast.declmod> prog

%%

prog:
  | d = decl; p = prog { {mname = p.mname; l = d::p.l} }
  | EOF | DOT { {mname = "__main__"; l = []} }
  | LPAREN; p = prog; RPAREN {p}
  ;

decl:
  | MODULE; m = ID; COLON; p = prog { Module {mname = m; l = p.l } }
  | LET; f = ID; p = paramlist; t = expr; COLONEQ; e = expr { Function {name = f; p = p; t = t; e = e} }
  | CONST; c = ID { Constant {cname = c} }
//  | PROJ; f = ID; p = paramlist; t = expr; COLONEQ; e = expr { Proj {name = f; p = p; t = t; e = e} }
  ;   

paramlist:
  | LTHAN; p = param; GTHAN; l = paramlist { p::l }
  | COLON {[]}
  ;

param:
  | v = ID; COLON; e = expr { v, e }

expr: 
  | f = expr; e = expr { Application (f, e) }
  | e1 = expr; STAR; e2 = expr { Product (e1, e2) }
  | e1 = expr; PLUS; e2 = expr { Sum (e1, e2) }
  | x = expr; RARROW; e = expr { Arrow (x, e) }
  | s = simplexpr; { s }
  | e1 = expr; COMMA; e2 = expr { Comma (e1, e2) }
  | f = func { Func f }
  | LCBRACKETS; l = exprlist { FinSet l }
  /* | IF; e1 = expr; THEN; e2 = expr; ELSE; e3 = expr { If (e1, e2, e3) } */
  | LPAREN; e = expr; RPAREN {e}
  ;

simplexpr:
  | INT_TYPE { Const IntType }
  | BOOL_TYPE { Const BoolType }
  | CAT { Cat }
  | i = INT { Const (IntConst i) }
  | s = STRING { Const (StrConst s) }
  | TRUE { Const (BoolConst true) }
  | FALSE { Const (BoolConst false) }
  | EMPTY { Const Empty }
  | e1 = simplexpr; COMMA; e2 = simplexpr { Comma (e1, e2) }
  | x = ID { Var x }
  | LPAREN; e = simplexpr; RPAREN {e}
  ;

exprlist:
  | e = expr; l = exprlist { e::l }
  | RCBRACKETS { [] }
  ;

func: 
  | f = func; BAR g = func { Bar (f, g) }
  | x = simplexpr; RDARROW; e = expr { Morph (x, e) }
  (*| x = IDF { FVar x }*)
  | LPAREN; f = func; RPAREN {f}
  ;