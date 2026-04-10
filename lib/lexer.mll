{
    open Parser
}

let white = [' '-'\t']+
let digit = ['0'-'9']
let low_letter = ['a'-'z']
let up_letter = ['A'-'Z']
let number = '-'? digit+
let var_name = ('_' | up_letter) ('_' | low_letter | up_letter | digit)*
let symb_name = low_letter ('_' | low_letter | up_letter | digit)*

rule read = parse
    | white { read lexbuf }
    | ":-" { IF }
    | "." { DOT }
    | "," { COMMA }
    | "(" { LPAREN }
    | ")" { RPAREN }
    | "?-" { QUERYSIGN }
    | "*" { MULT }
    | "+" { PLUS }
    | "-" { MINUS }
    | "/" { DIV }
    | "<" { LT }
    | ">" { GT }
    | ":q" { QUIT }
    | "is" { IS }
    | number { NUMBER (int_of_string (Lexing.lexeme lexbuf)) } 
    | var_name { VAR (Lexing.lexeme lexbuf) }
    | symb_name { SYMBOL (Lexing.lexeme lexbuf) }
    | eof { EOF }