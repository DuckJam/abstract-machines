{
  open Parser
  exception Lexing_error of string
}

let digit = ['0'-'9']
let alpha = ['a'-'z' 'A'-'Z' '_']
let identifier = alpha (alpha | digit | '\'' | '-')*
let whitespace = [' ' '\t' '\r' '\n']+

rule token = parse
  | whitespace { token lexbuf }
  | "=>" { ARROW }
  | "::" { CONS }
  | "machine" { MACHINE }
  | "registers" { REGISTERS }
  | "init" { INIT }
  | "final" { FINAL }
  | "rule" { RULE }
  | "when" { WHEN }
  | '-' digit+ as n { INT (int_of_string n) }
  | digit+ as n { INT (int_of_string n) }
  | '$' identifier as name { IDENT name }
  | '_' { UNDERSCORE }
  | identifier as name { IDENT name }
  | ':' { COLON }
  | '=' { EQUALS }
  | ',' { COMMA }
  | '[' { LBRACKET }
  | ']' { RBRACKET }
  | '(' { LPAREN }
  | ')' { RPAREN }
  | ';' { SEMICOLON }
  | eof { EOF }
  | _ as c {
      raise (Lexing_error (Printf.sprintf "unexpected character '%c'" c))
    }