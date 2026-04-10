%{
    open Ast
%}

%token DOT
%token COMMA
%token IF
%token IS
%token MULT PLUS MINUS DIV
%token GT LT
%token <string> VAR
%token <string> SYMBOL
%token <int> NUMBER
%token LPAREN RPAREN
%token QUERYSIGN
%token QUIT
%token EOF

%start <prog> prog

%%

prog:
    | cl = clause_list; EOF { Clauses(cl) }
    | q = query; EOF { Query(q) }
    | QUIT; EOF { Quit }
    ;

clause_list:
    | c = clause; cl = clause_list { c :: cl }
    | c = clause; { [c] }
    ;

clause:
    | t = symbol; DOT { [t] }
    | hd = symbol; IF; tl = goal_list; DOT { hd :: tl }
    ;

goal_list:
    | g = goal; COMMA; gs = goal_list { g :: gs }
    | g = goal { [g] }
    ;

goal:
    | s = symbol { s }
    | IS; LPAREN; var = VAR; COMMA; expr = arithmetic; RPAREN { PTIs(PTVar(var), expr) }
    | var = VAR; IS; expr = arithmetic { PTIs(PTVar(var), expr) }
    | exp1 = arithmetic; GT; exp2 = arithmetic { PTGt(exp1, exp2) }
    | exp1 = arithmetic; LT; exp2 = arithmetic { PTLt(exp1, exp2) }
    ;

symbol:
    | sym = SYMBOL { PTSym(sym, []) }
    | sym = SYMBOL; LPAREN; tl = term_list; RPAREN { PTSym(sym, tl) }
    ;

term_list:
    | t = term; COMMA; tl = term_list { t :: tl }
    | t = term { [t] }
    ;

term:
    | sym = symbol { sym }
    | var = VAR { PTVar(var) }
    | num = NUMBER { PTNum(num) }
    ;

arithmetic:
    | v1 = values; PLUS; v2 = values { (v1, Plus, v2) }
    | v1 = values; MINUS; v2 = values { (v1, Minus, v2) }
    | v1 = values; MULT; v2 = values { (v1, Mult, v2) }
    | v1 = values; DIV; v2 = values { (v1, Div, v2) }
    | v = values { (v, Val, v) } 
    ;

values:
    | var = VAR { PTVar(var) }
    | num = NUMBER { PTNum(num) }
    ;

query:
    | QUERYSIGN; t = goal_list; DOT { t }

