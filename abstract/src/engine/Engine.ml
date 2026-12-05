(* src/machines/rewrite.ml *)

(* A rule either doesn't apply (None) or produces the next state *)
type 'state rule = {
  name : string;
  apply : 'state -> 'state option;
}


type 'state machine = {
  name : string;
  description : string;
  rules : 'state rule list;
  init : Expression.expr -> 'state;
  is_final : 'state -> bool;
  view : 'state -> (string * string list) list;
}

type packed = Pack : 'state machine -> packed

(* All the machines we know about 
let all_rules : packed list = [
  Pack Rules.secd; Pack Cek.machine; Pack Krivine.machine;
]
let find_rule name = List.find_opt (fun (Pack m) -> m.name = name) all_rules
*)

(* Try rules in order; return the first that fires, with its name *)
let step (m : 'state machine) (st : 'state) : (string * 'state) option =
  let rec go = function
    | [] -> None
    | r :: rest ->
        (match r.apply st with
         | Some st' -> Some (r.name, st')
         | None -> go rest)
  in
  go m.rules

(* Run to a final state, with fuel. Returns the trace of (rule, state). *)
type 'state outcome = Final | Stuck | OutOfFuel

let run ?(fuel = 100_000) m st =
  let rec go n st trace =
    if m.is_final st then (Final, st, List.rev trace)
    else if n = 0 then (OutOfFuel, st, List.rev trace)
    else match step m st with
      | None -> (Stuck, st, List.rev trace)
      | Some (r, st') -> go (n - 1) st' ((r, st') :: trace)
  in
  go fuel st []


