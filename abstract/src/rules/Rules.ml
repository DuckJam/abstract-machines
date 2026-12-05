include Term
include Term_to_string
module Lexer = Lexer
module Parser = Parser

let parse (source : string) : machine_def =
  let lexbuf = Lexing.from_string source in
  Parser.main Lexer.token lexbuf