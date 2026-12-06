open Rules

let () =
  assert (
    Printing.Term_to_string.string_of_value
      (Con ("Tuple", [Int 1; Int 2]))
    = "(1, 2)"
  );
  assert (
    string_of_value (Con ("Cons", [Int 1; Con ("Nil", [])]))
    = "1 :: []"
  );
  assert (
    string_of_pattern (PCon ("Frame", [PVar "s"; PWild]))
    = "Frame(s, _)"
  );
  assert (
    string_of_template (TCall ("lookup", [TVar "x"; TVar "e"]))
    = "lookup(x, e)"
  );
  assert (
    string_of_template (
      TCon ("Cons", [TCon ("Cons", [TInt 1; TInt 2]); TInt 3])
    )
    = "(1 :: 2) :: 3"
  );
  let machine = {
    name = "M";
    registers = ["S"];
    init = ["S", TCon ("Nil", [])];
    final = ["S", PWild];
    rules = [{
      name = "done";
      lhs = ["S", PWild];
      rhs = ["S", TCon ("Nil", [])];
      guard = Some (TCall ("is_done", [TVar "S"]));
      rpos = { line = 0; col = 0 };
    }];
    mpos = { line = 0; col =0; };
    ipos = { line = 0; col =0; };
    fpos = { line = 0; col =0; };
  } in
  assert (
    string_of_machine_def machine
    = "machine M\nregisters S\n\ninit S = []\nfinal S = _\n\n\
       rule done: S = _\n  => S = [] when is_done(S)"
  );
