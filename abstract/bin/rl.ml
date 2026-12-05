(* rl: run a machine defined in a .rl file on a program.

   usage: rl MACHINE.rl PROGRAM [--trace] [--fuel N]

   PROGRAM is an expression in the object language, or a path to a file
   containing one. Exit status: 0 = reached a final state, 1 = problem. *)
open Rules

let read_file path =
  let ic = open_in_bin path in
  let n = in_channel_length ic in
  let s = really_input_string ic n in
  close_in ic;
  s

let parse_program s =
  try Ok (Expression.parse s) with
  | Expression.Lexer.Lexing_error m -> Error m
  | Expression.Parser.Error -> Error "syntax error"

let print_diag path (d : Validate.diag) =
  Printf.eprintf "%s:%d:%d: %s: %s\n" path d.pos.line d.pos.col
    (Validate.string_of_severity d.sev)
    d.msg

let show_state def st =
  List.iter
    (fun (reg, items) ->
      Printf.printf "  %-8s %s\n" reg
        (if items = [] then "(empty)" else String.concat " | " items))
    (Interpreter.view def st)

let execute def st0 ~trace ~fuel =
  let rules = Interpreter.rules_of def in
  let is_final = Interpreter.is_final def in
  if trace then begin
    print_endline "step 0";
    show_state def st0
  end;
  let rec go n st steps =
    if is_final st then (Rewrite.Final, st, steps)
    else if n = 0 then (Rewrite.Out_of_fuel, st, steps)
    else
      match Rewrite.step rules st with
      | None -> (Rewrite.Stuck, st, steps)
      | Some (name, st') ->
          if trace then begin
            Printf.printf "step %d  [%s]\n" (steps + 1) name;
            show_state def st'
          end;
          go (n - 1) st' (steps + 1)
  in
  let outcome, st, steps = go fuel st0 0 in
  let label =
    match outcome with
    | Rewrite.Final -> "final state"
    | Rewrite.Stuck -> "STUCK"
    | Rewrite.Out_of_fuel -> "OUT OF FUEL"
  in
  Printf.printf "\n%s after %d steps\n" label steps;
  show_state def st;
  if outcome = Rewrite.Stuck then begin
    print_endline "\nwhy no rule applies:";
    List.iter
      (fun (name, why) -> Printf.printf "  %-14s %s\n" name why)
      (Interpreter.explain_stuck def st)
  end;
  exit (if outcome = Rewrite.Final then 0 else 1)

let main machine_path program ~trace ~fuel =
  match Validate.load (read_file machine_path) with
  | Error d ->
      print_diag machine_path d;
      exit 1
  | Ok (def, diags) -> (
      List.iter (print_diag machine_path) diags;
      if List.exists (fun (d : Validate.diag) -> d.sev = Validate.Err) diags
      then exit 1;
      let prog_src =
        if Sys.file_exists program then read_file program else program
      in
      match parse_program prog_src with
      | Error m ->
          Printf.eprintf "program: %s\n" m;
          exit 1
      | Ok e -> (
          match Interpreter.init_state def (Encode.of_expr e) with
          | None ->
              prerr_endline
                "init failed: a primitive in the init section returned nothing";
              exit 1
          | Some st0 -> execute def st0 ~trace ~fuel))

let usage () =
  prerr_endline "usage: rl MACHINE.rl PROGRAM [--trace] [--fuel N]";
  prerr_endline
    "  PROGRAM is an expression, or a path to a file containing one";
  exit 2

let () =
  let trace = ref false and fuel = ref 100_000 and positional = ref [] in
  let rec go = function
    | [] -> ()
    | "--trace" :: rest ->
        trace := true;
        go rest
    | [ "--fuel" ] -> usage ()
    | "--fuel" :: n :: rest -> (
        match int_of_string_opt n with
        | Some k ->
            fuel := k;
            go rest
        | None -> usage ())
    | x :: rest ->
        positional := x :: !positional;
        go rest
  in
  go (List.tl (Array.to_list Sys.argv));
  match List.rev !positional with
  | [ machine_path; program ] ->
      main machine_path program ~trace:!trace ~fuel:!fuel
  | _ -> usage ()