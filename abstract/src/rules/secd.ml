(* src/machines/secd.ml *)
open Expression
open Engine

type state = { s : value list; e : env; c : ctrl list; d : (value list * env * ctrl list) list }

let rule name apply = { Engine.name; apply }

let rules : state Engine.rule list = [
  rule "const" (function
    | { c = CExpr (EValue v) :: c; s; _ } as st -> Some { st with s = v :: s; c }
    | _ -> None);

  rule "var" (function
    | { c = CExpr (EVar x) :: c; e; s; _ } as st ->
        Option.map (fun v -> { st with s = v :: s; c }) (lookup_env x e)
    | _ -> None);

  rule "lambda" (function
    | { c = CExpr (EAbs (x, b)) :: c; e; s; _ } as st ->
        Some { st with s = VClosure ( (x, b), e) :: s; c }
    | _ -> None);

  rule "app-push" (function
    | { c = CExpr (EApp (f, a)) :: c; _ } as st ->
        Some { st with c = CExpr a :: CExpr f :: CApp :: c }
    | _ -> None);

  rule "apply" (function
    | { s = VClosure ((x, b), e') :: v :: s; c = CApp :: c; e; d } ->
        Some { s = []; e = (x, v) :: e'; c = [CExpr b]; d = (s, e, c) :: d }
    | _ -> None);

  rule "return" (function
    | { s = v :: _; c = []; d = (s', e', c') :: d; _ } ->
        Some { s = v :: s'; e = e'; c = c'; d }
    | _ -> None);

  (* binop-push and binop-apply likewise *)
]

let machine : state Engine.machine = {
  name = "SECD";
  description = "SECD machine";
  rules;
  is_final = (function { s = [_]; c = []; d = []; _ } -> true | _ -> false);
  init = (fun ex -> { s = []; e = []; c = [CExpr ex]; d = [] });
  view = (fun st -> [ "STACK", List.map str_value st.s; (* ... *) ]);
}