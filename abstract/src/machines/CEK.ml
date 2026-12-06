open Expression
open Printing.Expr_to_string

type state = (expr * env * kont)

let name = "CEK"

let step (s: state) : state = 
  match s with
  | (EValue v,  e, k) -> (EReturn v, e, k)
  | (EVar x , e, k) -> 
    begin try
    let v = List.assoc x e in (EReturn v, e, k)
    with Not_found -> invalid_arg "unbound variable" end
  | (EApp (e1, e2), r , k ) -> (e1, r, KAppArg (e2, r, k))
  | (EAbs lam, r, KAppArg (e, r', k )) -> (e, r', KAppFun (lam, r, k))
  | (EAbs lam, r, KAppFun ((var, e), r', k )) -> 
    (e, ((var,  (VClosure(lam, r))) :: r') , k)
  | (EAbs lam, r, k) -> (EReturn(VClosure(lam, r)), r, k) 
  | (EBinOp  (op, e1, e2), r, k ) -> (e1, r, KBinApp1 (op, e2, r, k))
  | (EIf (eIf, eThen, eElse), r, k) -> (eIf, r, KIf(eThen, eElse, r, k))
  | (ENil, r, k) -> (EReturn VNil, r, k)
  | (ECons (e1, e2), r, k) -> (e1, r, KCons (e2, r, k))
  | (EMatch (e, e1, v, vs, e2), r, k) -> (e, r, KMatch (e1, v, vs, e2, r, k))
  | (EReturn v, r', k') ->
    match v with
    | VClosure ((var, e), r) -> (e, r, k')
    | _ -> match k' with
      | KBinApp1 (op, e2, r, k) -> (e2, r, KBinApp2(op, v, r, k))
      | KBinApp2 (op, v1, r, k) -> (EReturn(evalBinOp op v1 v), r, k)
      | KAppArg (e, r, k) -> (e, r, k)
      | KAppFun ((var, e), r, k)-> (e, ((var, v)::r) ,k)
      | KIf(eThen, eElse, r, k) -> (
        match v with VBool b -> 
          if b
          then (eThen, r, k)
          else (eElse, r, k)
        | _ -> invalid_arg "if statement evaluated to something that isnt a bool" 
        )
      | _  -> invalid_arg "trying to evaluate empty kont"


let is_final (s : state) : bool = 
    match s with
    |(EReturn _, _, Empty) -> true
    | _ -> false

let string_state (sigma : state) : string = 
  let (e, r, k) = sigma in 
  "C: "^(str_expr e)^"\n"^(print_env r)^"\n"^(print_kont k)

let print_state (sigma : state) = 
  let (e, r, k) = sigma in
    let () = Format.fprintf Format.std_formatter "%s" (print_expr e)
    and () = Format.fprintf Format.std_formatter "%s" (print_env r)
    and () = Format.fprintf Format.std_formatter "%s" (print_kont k) in ()

let rec terminal (sigma : state) : state =
  let () = print_state sigma
  in 
    if (is_final sigma) 
    then sigma
    else terminal (step sigma)


let inject (exp: expr) : state = 
  let (r : env) =  [] in (exp, r, Empty)

let view (sigma: state) : (string * string list) list  = 
  let (e, r, k) = sigma in 
    [("EXPR", [str_expr e]); ("VALENV", str_env r); ("KONT", str_kont k)]