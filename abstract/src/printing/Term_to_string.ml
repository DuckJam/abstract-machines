open Rules__.Term

let join = String.concat

let string_of_constructor name args =
  match name, args with
  | "Nil", [] -> "[]"
  | "Tuple", values -> "(" ^ join ", " values ^ ")"
  | _, [] -> name
  | _ -> Printf.sprintf "%s(%s)" name (join ", " args)

let rec string_of_value = function
  | Int n -> string_of_int n
  | Bool b -> string_of_bool b
  | Var name -> name
  | Nil -> "[]"
  | Con ("Nil", []) -> "[]"
  | Con ("Cons", [head; tail]) ->
      let head_string = string_of_value head in
      let head_string =
        match head with
        | Con ("Cons", [_; _]) -> "(" ^ head_string ^ ")"
        | _ -> head_string
      in
      head_string ^ " :: " ^ string_of_value tail
  | Con (name, args) ->
      string_of_constructor name (List.map string_of_value args)
  | Str s -> s

let rec string_of_pattern = function
  | PWild -> "_"
  | PVar name -> name
  | PBool b -> string_of_bool b
  | PInt n -> string_of_int n
  | PCon ("Nil", []) -> "[]"
  | PCon ("Cons", [head; tail]) ->
      let head_string = string_of_pattern head in
      let head_string =
        match head with
        | PCon ("Cons", [_; _]) -> "(" ^ head_string ^ ")"
        | _ -> head_string
      in
      head_string ^ " :: " ^ string_of_pattern tail
  | PCon (name, args) ->
      string_of_constructor name (List.map string_of_pattern args)

let rec string_of_template = function
  | TVar name -> name
  | TInt n -> string_of_int n
  | TCon ("Nil", []) -> "[]"
  | TCon ("Cons", [head; tail]) ->
      let head_string = string_of_template head in
      let head_string =
        match head with
        | TCon ("Cons", [_; _]) -> "(" ^ head_string ^ ")"
        | _ -> head_string
      in
      head_string ^ " :: " ^ string_of_template tail
  | TCon (name, args) ->
      string_of_constructor name (List.map string_of_template args)
  | TCall (name, args) ->
      Printf.sprintf "%s(%s)" name (join ", " (List.map string_of_template args))

let string_of_bindings render bindings =
  bindings
  |> List.map (fun (register, value) -> register ^ " = " ^ render value)
  |> join ", "

let string_of_rule_def rule =
  let guard =
    match rule.guard with
    | None -> ""
    | Some value -> " when " ^ string_of_template value
  in
  Printf.sprintf "rule %s: %s\n  => %s%s"
    rule.name
    (string_of_bindings string_of_pattern rule.lhs)
    (string_of_bindings string_of_template rule.rhs)
    guard

let string_of_machine_def machine =
  let header =
    Printf.sprintf "machine %s\nregisters %s\n\ninit %s\nfinal %s"
      machine.name
      (join ", " machine.registers)
      (string_of_bindings string_of_template machine.init)
      (string_of_bindings string_of_pattern machine.final)
  in
  match machine.rules with
  | [] -> header
  | rules -> header ^ "\n\n" ^ join "\n\n" (List.map string_of_rule_def rules)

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