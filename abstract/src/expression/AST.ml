type op = Add | Mul | Sub | Div | Eq | Lt | Gt | LEq | GEq | And | Or
type var = string
type addr = int

type expr 
  = EVar of var 
  | EAbs of lambda
  | EApp of (expr * expr)
  | EValue of value
  | EBinOp of (op * expr * expr)
  | EReturn of value
  | EIf of (expr * expr * expr)
  | ENil
  | ECons of expr * expr
  | EMatch of expr * expr * value * value * expr
  (* match e with [] -> e1 | x :: xs -> e2 *)

and lambda = (var * expr)
and value = 
    VClosure of (lambda * env)
  | VInt of int
  | VBool of bool
  | VNil
  | VCons of value * value
  | VAddr of addr
(* domain of values / dentorable values , 
closure is lambda term paired with environment that defines the values of its free variables*)

and env = (var * value) list

(* store env = (var * addr) list *)

let lookup_env (x: var) (e: env) : value option =  List.assoc_opt x e