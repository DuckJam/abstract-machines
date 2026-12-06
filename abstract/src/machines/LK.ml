open Expression
open Printing.Expr_to_string

type state = (expr * env * store * kontstack)

let name = "LK"

let step (sigma: state): state = 
  match sigma with
  | (EVar x, r, s, k) ->    
    begin try
    let va = List.assoc x r in
    match va with 
    | VAddr a -> (
      let v = List.assoc a s in
      match v with
      | SValue value -> (EReturn value, r, s, k)
      | SThunk t -> (
        match t with
          | TComputed (v, r')-> (EReturn v, r', s, k)
          | TDelayed (e, r') -> (e, r', s, KFun a :: k)
        )
      | _ -> invalid_arg "Found storable other than value")
    | _ -> invalid_arg "Found value other than address"
    with Not_found -> invalid_arg "unbound variable" end

  | (EValue v, r, s, k) -> (EReturn v, r, s, k)

  | (EApp (eFun, eArg), r, s, k) -> 
    let a = next_addr s in
    let s' = (a, SThunk (TDelayed(eArg, r)))::s in
    (eFun, r, s', KArg a :: k)

  | (EAbs (v, e), r, s, KArg a :: k) -> 
    let r' = (v, VAddr a) :: r in
    (e, r', s, k)

  | (EBinOp(op, e1, e2), r, s, k) -> (e1, r, s, KOpLeft(op, e2, r) :: k)

  | (EIf(eIf, eThen, eElse), r, s, k) -> (eIf, r, s, KIf(eThen, eElse, r)::k)

  | (EReturn v, r, s, KFun addr :: k) -> 
    begin try
      let s' = (addr, SThunk (TComputed(v, r))) :: (List.remove_assoc addr s) in (EReturn v, r, s', k)
    with Not_found -> invalid_arg "address not found" end

  | (EReturn v, r, s, k :: ktail) -> (
    match v with
    | VClosure ((var, e), r') -> (e, r', s, k::ktail)
    | _ -> (
      match k with
      | KOpLeft (op, e2, env) -> (e2, env, s, KOpRight(op, v) :: ktail)
      | KOpRight (op, v1) -> (EReturn(evalBinOp op v1 v), r, s, ktail)
      | KIf (eThen, eElse, r') -> (
        match v with
        | VBool b -> if b then (eThen, r', s, ktail) else (eElse, r', s, ktail)
        | _ -> invalid_arg "if statement evaluated to something that isnt a bool" 
      )
      | _ -> invalid_arg "trying to evaluate empty kont"
    )
  )
  | _ -> invalid_arg "expression not implemented for krivine"


let is_final (s : state) : bool = 
  match s with
  |(EReturn _, _, _, []) -> true
  | _ -> false

let rec terminal (sigma : state) : state =
  let (e, r, s, k) = sigma in
    let () = Format.fprintf Format.std_formatter "%s" (print_expr e)
    and () = Format.fprintf Format.std_formatter "%s" (print_env r)
    and () = Format.fprintf Format.std_formatter "%s" (print_store s)
    and () = Format.fprintf Format.std_formatter "%s" (print_kontstack k)
  in
    if (is_final sigma) 
    then sigma
    else terminal (step sigma)


let inject (exp: expr) : state = 
  let (r : env) = [] 
  and (p : store) = []
  and (k : kontstack) = []
  in (exp, r, p, k)

let string_state (sigma : state) : string = 
  let (e, r, s, k) = sigma in 
  "C: "^(str_expr e)^"\n"^(print_env r)^"\n"^(print_store s)^"\n"^(print_kontstack k)

let view (sigma: state) : (string * string list) list  = 
  let (e, r, s, k) = sigma in 
    [("EXPR", [str_expr e]); ("ADDRENV", str_env r); ("STORE", str_store s);("KONT", str_kontstack k)]