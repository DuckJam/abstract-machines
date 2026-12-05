%{
  open Term

  let is_constructor name =
    String.length name > 0
    && name.[0] >= 'A'
    && name.[0] <= 'Z'

  let make_list make_nil make_cons items =
    List.fold_right (fun item tail -> make_cons item tail) items make_nil

  let pattern_list items =
    make_list (PCon ("Nil", [])) (fun head tail -> PCon ("Cons", [head; tail])) items

  let template_list items =
    make_list (TCon ("Nil", [])) (fun head tail -> TCon ("Cons", [head; tail])) items
%}

%token <int> INT
%token <string> IDENT
%token MACHINE REGISTERS INIT FINAL RULE WHEN
%token ARROW CONS COLON EQUALS COMMA UNDERSCORE
%token LBRACKET RBRACKET LPAREN RPAREN SEMICOLON EOF

%right CONS

%start <Term.machine_def> main

%%

main:
  | machine = machine_decl EOF { machine }

machine_decl:
  | MACHINE name = IDENT
    REGISTERS registers = separated_nonempty_list(COMMA, IDENT)
    INIT init = bindings_template
    FINAL final = bindings_pattern
    rules = list(rule_def)
    {
      { name; registers; init; final; rules ;
      mpos = { line = 0; col =0 ; };
      ipos = { line = 0; col =0 ; };
      fpos = { line = 0; col =0 ; };
      }
    }

rule_def:
  | RULE name = IDENT COLON
    lhs = bindings_pattern ARROW
    rhs = bindings_template
    guard = guard_opt
    {
      { name; lhs; rhs; guard ; rpos= { line = 0; col =0 ; } }
    }

guard_opt:
  | { None }
  | WHEN guard = template { Some guard }

bindings_pattern:
  | bindings = separated_nonempty_list(COMMA, pattern_binding) { bindings }

pattern_binding:
  | register = IDENT EQUALS value = pattern { register, value }

bindings_template:
  | bindings = separated_nonempty_list(COMMA, template_binding) { bindings }

template_binding:
  | register = IDENT EQUALS value = template { register, value }

pattern:
  | head = pattern_atom CONS tail = pattern { PCon ("Cons", [head; tail]) }
  | value = pattern_atom { value }

pattern_atom:
  | UNDERSCORE { PWild }
  | value = INT { PInt value }
  | name = IDENT {
      if is_constructor name then PCon (name, []) else PVar name
    }
  | name = IDENT LPAREN args = separated_list(COMMA, pattern) RPAREN {
      PCon (name, args)
    }
  | LBRACKET items = separated_list(SEMICOLON, pattern) RBRACKET {
      pattern_list items
    }
  | LPAREN first = pattern COMMA rest = separated_nonempty_list(COMMA, pattern) RPAREN {
      PCon ("Tuple", first :: rest)
    }
  | LPAREN value = pattern RPAREN { value }

template:
  | head = template_atom CONS tail = template { TCon ("Cons", [head; tail]) }
  | value = template_atom { value }

template_atom:
  | value = INT { TInt value }
  | name = IDENT {
      if is_constructor name then TCon (name, []) else TVar name
    }
  | name = IDENT LPAREN args = separated_list(COMMA, template) RPAREN {
      if is_constructor name then TCon (name, args) else TCall (name, args)
    }
  | LBRACKET items = separated_list(SEMICOLON, template) RBRACKET {
      template_list items
    }
  | LPAREN first = template COMMA rest = separated_nonempty_list(COMMA, template) RPAREN {
      TCon ("Tuple", first :: rest)
    }
  | LPAREN value = template RPAREN { value }