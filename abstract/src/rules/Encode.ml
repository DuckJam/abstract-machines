(* Converts the object-language AST into the untyped terms rules match on.
   This is what $prog is bound to in a machine's init. *)
open Term

let op_term (op : Expression.op) : value =
  match op with
  | Expression.Add -> Con ("Add", [])
  | Expression.Sub -> Con ("Sub", [])
  | Expression.Mul -> Con ("Mul", [])
  | Expression.Div -> Con ("Div", [])
  | Expression.Lt -> Con ("Lt", [])
  | Expression.Eq -> Con ("Eq", [])
  | Expression.Gt -> Con ("Gt", [])
  | Expression.LEq -> Con ("Lte", [])
  | Expression.GEq -> Con ("Gte", [])
  | Expression.And -> Con ("And", [])
  | Expression.Or -> Con ("Or", [])
  | Expression.Not -> Con ("Not", [])

let rec of_value (v : Expression.value) : value =
  match v with
  | Expression.VInt n -> Int n
  | Expression.VBool b ->  Bool b
  | Expression.VNil -> Con ("Nil", [])
  | Expression.VCons (h, t) -> Con ("Cons", [ of_value h; of_value t ])
  | Expression.VAddr a -> Con ("Addr", [ Int a ])
  | Expression.VClosure ((x, body), env) ->
      let env_terms = List.map (fun (var, v) -> (var, of_value v)) env in
      Con ("Closure", [ Str x; of_expr body; Con ("Env", List.map (fun (var, v) -> Con (var, [v])) env_terms) ])


and of_expr (e : Expression.expr) : value =
  match e with
  | Expression.EValue v -> Con ("Val", [ of_value v ])
  | Expression.ECons (h, t) -> Con ("Cons", [ of_expr h; of_expr t ])
  | Expression.EVar x -> Con ("Var", [ Str x ])
  | Expression.EBinOp (op, l, r) ->
      Con ("BinOp", [ op_term op; of_expr l; of_expr r ])
  | Expression.EApp (f, a) -> Con ("App", [ of_expr f; of_expr a ])
  | Expression.EAbs (x, b) -> Con ("Abs", [ Str x; of_expr b ])
  | Expression.EReturn v -> Con ("Return", [ of_value v ])
  | Expression.EIf (c, t, e) -> Con ("If", [ of_expr c; of_expr t; of_expr e ])
  | Expression.EMatch (e, e1, v, vs, e2) ->
      Con ("Match", [ of_expr e; of_expr e1; of_value v; of_value vs; of_expr e2 ])
  | Expression.ENil -> Con ("Nil", [])