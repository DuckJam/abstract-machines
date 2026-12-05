open Rules__.Term

module Interpreter = Rules__.Interpreter
module StateMap = Interpreter.SMap

let parse_program source =
  try Ok (Expression.parse source) with
  | Expression.Lexer.Lexing_error message -> Error message
  | Expression.Parser.Error -> Error "syntax error"

let show_state def state =
  List.map
    (fun register ->
      let items =
        match StateMap.find_opt register state with
        | None -> []
        | Some value -> (
            match list_of_value value with
            | Some values -> List.map (show 5) values
            | None -> [ show 5 value ])
      in
      Printf.sprintf "  %-8s %s" register
        (if items = [] then "(empty)" else String.concat " | " items))
    def.registers
  |> String.concat "\n"

let init_state def program =
  let init_bindings = StateMap.singleton "$prog" program in
  List.fold_left
    (fun state (register, template) ->
      Option.bind state (fun current ->
          Option.map
            (fun value -> StateMap.add register value current)
            (Interpreter.inst template init_bindings)))
    (Some StateMap.empty) def.init

let is_final def state =
  def.final <> []
  && List.for_all
       (fun (register, pattern) ->
         match StateMap.find_opt register state with
         | None -> false
         | Some value ->
             Option.is_some
               (Interpreter.match_ pattern value StateMap.empty))
       def.final

let rec step rules state =
  match rules with
  | [] -> None
  | rule :: rest -> (
      match rule.Engine.apply state with
      | Some next_state -> Some (rule.Engine.name, next_state)
      | None -> step rest state)

let run ~machine_source ~program_source ~trace ~fuel =
  if fuel < 0 then Error "Fuel must be a non-negative integer."
  else
    let machine =
      try Ok (Rules__.Syntax.parse_machine machine_source) with
      | Rules__.Syntax.Syntax_error (pos, message) ->
          Error
            (Printf.sprintf "Machine:%d:%d: %s" pos.line pos.col message)
    in
    match machine with
    | Error message -> Error message
    | Ok def -> (
        match parse_program program_source with
        | Error message -> Error ("Program: " ^ message)
        | Ok expr -> (
            match init_state def (Rules__.Encode.of_expr expr) with
            | None ->
                Error
                  "Initialization failed: an init primitive returned no value."
            | Some initial_state ->
                let rules = List.map Interpreter.compile def.rules in
                let output = Buffer.create 256 in
                let emit_state label state =
                  Buffer.add_string output (label ^ "\n");
                  Buffer.add_string output (show_state def state);
                  Buffer.add_char output '\n'
                in
                if trace then emit_state "step 0" initial_state;
                let rec execute remaining steps state =
                  if is_final def state then
                    (`Final, state, steps)
                  else if remaining = 0 then
                    (`Out_of_fuel, state, steps)
                  else
                    match step rules state with
                    | None -> (`Stuck, state, steps)
                    | Some (rule_name, next_state) ->
                        if trace then
                          emit_state
                            (Printf.sprintf "step %d  [%s]" (steps + 1)
                               rule_name)
                            next_state;
                        execute (remaining - 1) (steps + 1) next_state
                in
                let outcome, state, steps =
                  execute fuel 0 initial_state
                in
                let label =
                  match outcome with
                  | `Final -> "Final state"
                  | `Stuck -> "STUCK"
                  | `Out_of_fuel -> "OUT OF FUEL"
                in
                Buffer.add_string output
                  (Printf.sprintf "\n%s after %d steps\n" label steps);
                emit_state "State" state;
                if outcome = `Stuck then
                  Buffer.add_string output "\nNo rule applies to this state.\n";
                Ok (Buffer.contents output)))
