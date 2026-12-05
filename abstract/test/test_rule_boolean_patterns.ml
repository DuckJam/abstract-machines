let () =
  let machine =
    Rules__.Syntax.parse_machine
      {|
machine BooleanPatterns
registers C
init C = 0
rule true-case: C = true => C = 0
|}
  in
  match machine.rules with
  | [ rule ] ->
      assert (rule.lhs = [ ("C", Rules__.Term.PBool true) ]);
      assert (rule.rhs = [ ("C", Rules__.Term.TInt 0) ]);
      assert
        (Option.is_some
           (Rules__.Interpreter.match_ (Rules__.Term.PBool true)
              (Rules__.Term.Bool true)
              Rules__.Interpreter.SMap.empty))
  | _ -> assert false
