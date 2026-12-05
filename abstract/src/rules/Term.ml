(* ---- Runtime values: what a register holds while a machine runs ---- *)
type value =
  | Bool of bool
  | Int of int
  | Str of string   
  | Var of string       (* variable names from the program *)
  | Nil
  | Con of string * value list          (* Nil, Cons(h, t), Pair(a, b), Clos(x, b, e), ... *)

(* ---- Syntax of rules: what a user writes ---- *)

(* Left-hand side: matched against a register's contents, binds variables *)
type pattern =
  | PWild                               (* _ *)
  | PVar of string                      (* x : binds, or must be equal if repeated *)
  | PInt of int
  | PBool of bool
  | PCon of string * pattern list

(* Right-hand side: builds the new contents of a register *)
type template =
  | TVar of string                      (* also $prog, in init only *)
  | TInt of int
  | TCon of string * template list
  | TCall of string * template list     (* primitive, e.g. lookup(x, e) *)

type pos = { line : int; col : int }

type rule_def = {
  name : string;
  lhs : (string * pattern) list;        (* register -> pattern *)
  rhs : (string * template) list;       (* register -> new contents *)
  guard : template option;              (* must evaluate to True *)
  rpos : pos;                        (* where the rule starts, for diagnostics *)
}

type machine_def = {
  name : string;
  registers : string list;
  init : (string * template) list;
  final : (string * pattern) list;
  rules : rule_def list;
  mpos : pos; ipos : pos; fpos : pos;  (* where the machine, init, final start, for diagnostics *)
}

(* ---- Helpers ---- *)
let nil = Con ("Nil", [])
let cons h t = Con ("Cons", [h; t])
let pair a b = Con ("Pair", [a; b])

let rec list_of_value = function
  | Con ("Nil", []) -> Some []
  | Con ("Cons", [h; t]) -> Option.map (fun r -> h :: r) (list_of_value t)
  | _ -> None

(* Readable printing: [1, 2, 3], (a, b), Frame(...), with a depth limit
   so deeply nested closures and environments show as "..." *)
let rec show depth v =
  if depth <= 0 then "..."
  else match v with
    | Int n -> string_of_int n
    | Bool b -> string_of_bool b
    | Str s -> s
    | Con ("Nil", []) -> "[]"
    | Con ("Pair", [a; b]) ->
        Printf.sprintf "(%s, %s)" (show (depth - 1) a) (show (depth - 1) b)
    | Con ("Cons", [h; t]) ->
        (match list_of_value v with
         | Some items -> "[" ^ String.concat ", " (List.map (show (depth - 1)) items) ^ "]"
         | None -> show (depth - 1) h ^ " :: " ^ show (depth - 1) t)
    | Con (c, []) -> c
    | Con (c, args) -> c ^ "(" ^ String.concat ", " (List.map (show (depth - 1)) args) ^ ")"
    | Var x -> x 
    | _ -> "<unknown>"