type parsed_binop = Plus | Minus | Mult | Div | Val

type parsed_term =
  | PTIs of parsed_term * parsed_expr
  | PTNum of int
  | PTVar of string
  | PTSym of string * parsed_term list
  | PTGt of parsed_expr * parsed_expr
  | PTLt of parsed_expr * parsed_expr

and parsed_expr = parsed_term * parsed_binop * parsed_term

type parsed_clause = parsed_term list

type prog =
  | Clauses of parsed_clause list
  | Query of parsed_term list
  | Quit
