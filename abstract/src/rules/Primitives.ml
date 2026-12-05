open Term

let of_bool b = Con ((if b then "True" else "False"), [])

(* Each primitive is a partial function: None means "doesn't apply to these
   arguments", which makes the rule not fire (the machine ends up stuck)
   instead of raising an exception. *)

let arith f = function
  | [Int a; Int b] -> Some (Int (f a b))
  | _ -> None

let compare_ints f = function
  | [Int a; Int b] -> Some (of_bool (f a b))
  | _ -> None

let func_bools f = function
  | [Bool a; Bool b] -> Some (of_bool (f a b))
  | _ -> None

(* lookup(key, env): env is a list of Pair(key, value); first match wins,
   so inner bindings shadow outer ones *)
let lookup = function
  | [k; env] ->
      (match list_of_value env with
       | None -> None
       | Some entries ->
           List.find_map
             (function Con ("Pair", [k'; v]) when k' = k -> Some v | _ -> None)
             entries)
  | _ -> None

(* binop(op, a, b): takes the operator as it appears in the encoded program *)
let binop = function
  | [Con ("Add", []); Int a; Int b] -> Some (Int (a + b))
  | [Con ("Sub", []); Int a; Int b] -> Some (Int (a - b))
  | [Con ("Mul", []); Int a; Int b] -> Some (Int (a * b))
  | [Con ("Div", []); Int a; Int b] when b <> 0 -> Some (Int (a / b))
  | [Con ("Eq", []);  a; b] -> Some (Bool (a = b))
  | [Con ("Lt", []);  Int a; Int b] -> Some (Bool (a < b))
  | [Con ("Gt", []); Int a; Int b] -> Some (Bool (a > b))
  | [Con ("Lte", []); Int a; Int b] -> Some (Bool (a <= b))
  | [Con ("Gte", []); Int a; Int b] -> Some (Bool (a >= b))
  | [Con ("And", []); Bool a; Bool b] -> Some (Bool (a && b))
  | [Con ("Or", []); Bool a; Bool b] -> Some (Bool (a || b))
  | _ -> None

let evalif = function
  | [cond; then_; else_] ->
      (match cond with
       | Con ("True", []) -> Some then_
       | Con ("False", []) -> Some else_
       | _ -> None)
  | _ -> None

(* name -> (arity, implementation) *)
let table : (string * (int * (value list -> value option))) list = [
  "lookup", (2, lookup);
  "binop",  (3, binop);
  "evalif", (3, evalif);
  "add",    (2, arith ( + ));
  "sub",    (2, arith ( - ));
  "mul",    (2, arith ( * ));
  "lt",     (2, compare_ints ( < ));
  "gt",     (2, compare_ints ( > ));
  "lte",    (2, compare_ints ( <= ));
  "gte",    (2, compare_ints ( >= ));
  "eq",     (2, function [a; b] -> Some (Bool (a = b)) | _ -> None);
  "and",    (2, func_bools ( && ));
  "or",     (2, func_bools ( || ));
  "not",    (1, function [Bool b] -> Some (Bool (not b)) | _ -> None);
]

let arity name = Option.map fst (List.assoc_opt name table)

let call name args =
  match List.assoc_opt name table with
  | Some (n, f) when n = List.length args -> f args
  | _ -> None
