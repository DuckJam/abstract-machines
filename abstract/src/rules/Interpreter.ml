open Term
module SMap = Map.Make (String)
type state = value SMap.t 


let rec match_ p v b =
  match p, v with
  | PWild, _ -> Some b
  | PVar x, v ->
      (match SMap.find_opt x b with
       | None -> Some (SMap.add x v b)
       | Some v' -> if v = v' then Some b else None)    (* repeated variable: must be equal *)
  | PInt n, Int m when n = m -> Some b
  | PBool expected, Bool actual when expected = actual -> Some b
  | PCon (c, ps), Con (c', vs)
    when c = c' && List.length ps = List.length vs ->
      List.fold_left2 (fun acc p v -> Option.bind acc (match_ p v)) (Some b) ps vs
  | _ -> None

let rec sequence = function
  | [] -> Some []
  | x :: xs -> Option.bind x (fun v -> Option.map (List.cons v) (sequence xs))

let rec inst t b =
  match t with
  | TVar x -> SMap.find_opt x b
  | TInt n -> Some (Int n)
  | TCon (c, ts) -> Option.map (fun vs -> Con (c, vs)) (sequence (List.map (fun t -> inst t b) ts))
  | TCall (f, ts) ->
      Option.bind (sequence (List.map (fun t -> inst t b) ts)) (Primitives.call f)

let compile (r : rule_def) : state Engine.rule =
  { name = r.name;
    apply = (fun st ->
      let matched =
        List.fold_left (fun acc (reg, p) ->
          Option.bind acc (fun b ->
            Option.bind (SMap.find_opt reg st) (fun v -> match_ p v b)))
          (Some SMap.empty) r.lhs
      in
      Option.bind matched (fun b ->
        let guard_ok = match r.guard with
          | None -> true
          | Some g -> inst g b = Some (Con ("True", []))
        in
        if not guard_ok then None
        else
          (* every right-hand side reads the OLD bindings: updates are simultaneous *)
          List.fold_left (fun acc (reg, t) ->
            Option.bind acc (fun st' ->
              Option.map (fun v -> SMap.add reg v st') (inst t b)))
            (Some st) r.rhs)) }