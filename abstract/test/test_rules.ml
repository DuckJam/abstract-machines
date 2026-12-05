open Rules

let s = {|
machine SECD
registers S, E, C, D

init S = [], E = [], C = [$prog], D = []
final S = [_], C = [], D = []

rule const: C = Lit(n) :: c, S = s
         => C = c, S = n :: s

rule var: C = Var(x) :: c, E = e, S = s
       => C = c, S = lookup(x, e) :: s
|}

let () =
  let machine = Rules.parse s
  in
  assert (machine.name = "SECD");
  assert (machine.registers = ["S"; "E"; "C"; "D"]);
  assert (machine.init = [
    "S", TCon ("Nil", []);
    "E", TCon ("Nil", []);
    "C", TCon ("Cons", [TVar "$prog"; TCon ("Nil", [])]);
    "D", TCon ("Nil", []);
  ]);
  assert (machine.final = [
    "S", PCon ("Cons", [PWild; PCon ("Nil", [])]);
    "C", PCon ("Nil", []);
    "D", PCon ("Nil", []);
  ]);
  match machine.rules with
  | [const_rule; var_rule] ->
      assert (const_rule.name = "const");
      assert (const_rule.lhs = [
        "C", PCon ("Cons", [PCon ("Lit", [PVar "n"]); PVar "c"]);
        "S", PVar "s";
      ]);
      assert (const_rule.rhs = [
        "C", TVar "c";
        "S", TCon ("Cons", [TVar "n"; TVar "s"]);
      ]);
      assert (const_rule.guard = None);
      assert (var_rule.name = "var");
      assert (var_rule.rhs = [
        "C", TVar "c";
        "S", TCon ("Cons", [
          TCall ("lookup", [TVar "x"; TVar "e"]);
          TVar "s";
        ]);
      ]);
      assert (var_rule.guard = None)
  | _ -> assert false

  let parse_result s = 
  try Ok (Expression.parse s) with
  | Expression.Lexer.Lexing_error m -> Error m 
  | Expression.Parser.Error -> Error "syntax error"