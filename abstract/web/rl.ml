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

type session = {
  def : machine_def;
  rules : state Engine.rule list;
  initial : state;
  history : state list ref;
  error : string option ref;
}

type transition = Advanced of string * state | Final | Stuck | Failed of string

let create ~machine_source ~program_source =
  let parsed_machine =
    try Ok (Rules__.Syntax.parse_machine machine_source) with
    | Rules__.Syntax.Syntax_error (pos, message) ->
        Error (Printf.sprintf "Machine:%d:%d: %s" pos.line pos.col message)
  in
  match parsed_machine with
  | Error message -> Error message
  | Ok def -> (
      match parse_program program_source with
      | Error message -> Error ("Program: " ^ message)
      | Ok expr -> (
          match init_state def (Rules__.Encode.of_expr expr) with
          | None ->
              Error
                "Initialization failed: an init primitive returned no value."
          | Some initial ->
              Ok
                {
                  def;
                  rules = List.map Interpreter.compile def.rules;
                  initial;
                  history = ref [ initial ];
                  error = ref None;
                }))

let current session = List.hd !(session.history)

let current_steps session = List.length !(session.history) - 1

let advance session =
  let state = current session in
  if is_final session.def state then Final
  else
    try
      match step session.rules state with
      | Some (name, next_state) ->
          session.history := next_state :: !(session.history);
          session.error := None;
          Advanced (name, next_state)
      | None ->
          session.error := Some "No rule applies to this state.";
          Stuck
    with
    | Failure message | Invalid_argument message ->
        session.error := Some message;
        Failed message
    | Division_by_zero ->
        let message = "Division by zero.";
        session.error := Some message;
        Failed message

let back session =
  session.error := None;
  match !(session.history) with
  | _ :: (_ :: _ as rest) -> session.history := rest
  | _ -> ()

let reset session =
  session.history := [ session.initial ];
  session.error := None

let session_view session =
  let state = current session in
  let registers =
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
        `Assoc
          [
            ("name", `String register);
            ("items", `List (List.map (fun item -> `String item) items));
          ])
      session.def.registers
  in
  `Assoc
    [
      ("registers", `List registers);
      ("final", `Bool (is_final session.def state));
      ( "error",
        match !(session.error) with
        | None -> `Null
        | Some message -> `String message );
      ("steps", `Int (current_steps session));
    ]
  |> Yojson.Basic.to_string

let run_session session ~trace ~fuel =
  if fuel < 0 then Error "Fuel must be a non-negative integer."
  else
    let output = Buffer.create 256 in
    let emit_state label state =
      Buffer.add_string output (label ^ "\n");
      Buffer.add_string output (show_state session.def state);
      Buffer.add_char output '\n'
    in
    if trace then emit_state "step 0" (current session);
    let rec execute remaining =
      if is_final session.def (current session) then `Final
      else if remaining = 0 then `Out_of_fuel
      else
        match advance session with
        | Advanced (name, state) ->
            if trace then
              emit_state
                (Printf.sprintf "step %d  [%s]" (current_steps session) name)
                state;
            execute (remaining - 1)
        | Final -> `Final
        | Stuck -> `Stuck
        | Failed message -> `Failed message
    in
    let outcome = execute fuel in
    let state = current session in
    let label =
      match outcome with
      | `Final -> "Final state"
      | `Stuck -> "STUCK"
      | `Out_of_fuel -> "OUT OF FUEL"
      | `Failed message -> "ERROR: " ^ message
    in
    Buffer.add_string output
      (Printf.sprintf "\n%s after %d steps\n" label (current_steps session));
    emit_state "State" state;
    if outcome = `Stuck then
      Buffer.add_string output "\nNo rule applies to this state.\n";
    Ok (Buffer.contents output)

let run ~machine_source ~program_source ~trace ~fuel =
  match create ~machine_source ~program_source with
  | Error message -> Error message
  | Ok session -> run_session session ~trace ~fuel
