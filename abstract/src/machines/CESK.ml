open Expression
open Printing.Expr_to_string

type state = (expr * env * store * kont)

let name = "CESK"

let next_addr (p : store) : addr = 
  if List.is_empty p then 0 else List.length p + 1

let step (sigma : state) : state = 
  match sigma with
  | (EVar x , r, s, k) -> 
    begin try
    let va  = List.assoc x r in
    match va with
    | VAddr a -> (
      let v = List.assoc a s in 
        match v with 
        | SValue value -> (EReturn value, r, s, k)
        | _ -> invalid_arg "Found storable other than value")
    | _ -> invalid_arg "Found value other than address"
    with Not_found -> invalid_arg "unbound variable" end
  | (EApp (e1, e2), r , s, k ) -> (e1, r, s, KAppArg(e2, r, k))

  | (EAbs lam, r, s, KAppArg (e, r', k )) -> (e, r', s, KAppFun (lam, r, k))

  | (EAbs lam, r, s, KAppFun ((var, e), r', k )) -> 
    let a = next_addr s in
    let s' = (a, (SValue (VClosure(lam, r)))) :: s in 
    (e, ((var, VAddr a) :: r'), s' , k)

  | (EAbs lam, r, s, k) -> (EReturn(VClosure(lam, r)), r, s, k) 

  | (EValue v, r, s, k) -> (EReturn v, r, s, k)

  | (EBinOp  (op, e1, e2), r, s, k) -> (e1, r, s, KBinApp1 (op, e2, r, k))

  | (EIf (eIf, eThen, eElse), r, s, k) -> (eIf, r, s, KIf(eThen, eElse, r, k))

  | (EReturn v, r', s, k') -> (
    match v with
    | VClosure ((var, e), r) -> (e, r, s, k')
    | _ -> 
      match k' with 
      | KBinApp1 (op, e2, r, k) -> (e2, r, s, KBinApp2(op, v, r, k))
      | KBinApp2 (op, v1, r, k) -> (EReturn(evalBinOp op v1 v), r, s, k)
      | KAppArg (e, r, k) -> (e, r, s, k)
      | KAppFun ((var, e), r, k)-> 
        let a = next_addr s in
        let s' = (a, SValue v)::s in
        (e, ((var, VAddr a)::r), s', k)
      | KIf(eThen, eElse, r, k) -> (
        match v with VBool b -> 
          if b
          then (eThen, r, s, k)
          else (eElse, r, s, k)
        | _ -> invalid_arg "if statement evaluated to something that isnt a bool" 
        )
      | _  -> invalid_arg "trying to evaluate empty kont"
      )
  | (_, _, _, _) -> invalid_arg "invalid state for CESK machine"

let is_final (s : state) : bool = 
    match s with
    |(EReturn _, _, _, Empty) -> true
    | _ -> false

let string_state (sigma : state) : string = 
  let (c, e, s, k) = sigma in 
  "C: "^(str_expr c)^"\n"^(print_env e)^"\n"^(print_store s)^"\n"^(print_kont k)

let rec terminal (sigma : state) : state =
  let (c, e, s, k) = sigma in
    let () = Format.fprintf Format.std_formatter "%s" (print_expr c)
    and () = Format.fprintf Format.std_formatter "%s" (print_env e)
    and () = Format.fprintf Format.std_formatter "%s" (print_store s)
    and () = Format.fprintf Format.std_formatter "%s" (print_kont k)
  in
    if (is_final sigma) 
    then sigma
    else terminal (step sigma)


let inject (exp: expr) : state = 
  let (r : env) = [] in (exp, r, [], Empty)

let view (sigma: state) : (string * string list) list  = 
  let (c, e, s, k) = sigma in 
    [("EXPR", [str_expr c]); ("VALENV", str_env e); ("STORE", str_store s);("KONT", str_kont k)]