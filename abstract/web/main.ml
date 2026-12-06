open Js_of_ocaml
module Machine = Machines.Machine

let machines : (module Machine.S) list =
  [(module Machines.CEK); (module Machines.CESK); (module Machines.LK); (module Machines.SECD)]

type session = {
  step : unit -> unit;
  run : unit -> unit;
  back : unit -> unit;
  reset : unit -> unit;
  view : unit -> string;
}

let make_session (module M : Machine.S) expr : session =
  let history = ref [M.inject expr] in
  let error = ref None in
  let top () = List.hd !history in
  let step () = 
    let st = top () in
    if not (M.is_final st) then
      match M.step st with
      | st' -> history := st' :: !history; error := None
      | exception Failure msg -> error := Some msg
  in
  {
    step;
    run = (fun ()->
      let fuel = ref 100_000 in
      while !fuel > 0 && !error = None && not (M.is_final (top ())) do
        step (); decr fuel
      done);
    back = (fun ()-> 
      error := None;
      match !history with
      | _ :: (_ :: _ as rest) -> history := rest
      | _ -> ());
    reset = (fun ()-> error := None; history := [M.inject expr]);
    view = (fun ()-> 
      let st = top () in
      let s = M.string_state st in
      let s = if M.is_final st then s ^ "\n\n(final state)" else s in 
      match !error with
      | None -> s
      | Some e -> s^"\n\nError: "^e);
  }

let make_rule_session machine_source program_source =
  match
    Rl.create ~machine_source ~program_source
  with
  | Error message -> Error message
  | Ok rule_session ->
      Ok
        {
          step = (fun () -> ignore (Rl.advance rule_session));
          run =
            (fun () ->
              ignore
                (Rl.run_session rule_session ~trace:false ~fuel:100_000));
          back = (fun () -> Rl.back rule_session);
          reset = (fun () -> Rl.reset rule_session);
          view = (fun () -> Rl.session_output rule_session);
        }

let parse_result s = 
  try Ok (Expression.parse s) with
  | Expression.Lexer.Lexing_error m -> Error m 
  | Expression.Parser.Error -> Error "syntax error"

let get_el id coerce =
  match Dom_html.getElementById_coerce id coerce with
    | Some e -> e
    | None -> failwith ("missing element #"^id)

let rule_library =
  Js.Unsafe.js_expr
    {|
      ({
        names: function() {
          var prefix = "abstract-machine-rules:";
          try {
            return Object.keys(window.localStorage)
              .filter(function (key) { return key.indexOf(prefix) === 0; })
              .map(function (key) { return key.slice(prefix.length); })
              .sort();
          } catch (_error) {
            return [];
          }
        },
        source: function(name) {
          try {
            var raw = window.localStorage.getItem("abstract-machine-rules:" + name);
            var file = raw && JSON.parse(raw);
            return file && typeof file.source === "string" ? file.source : null;
          } catch (_error) {
            return null;
          }
        }
      })
    |}

let saved_rule_names () =
  let names : Js.string_array Js.t =
    Js.Unsafe.meth_call rule_library "names" [||]
  in
  Js.str_array names |> Js.to_array |> Array.to_list |> List.map Js.to_string

let saved_rule_source name =
  let source : Js.js_string Js.t Js.opt =
    Js.Unsafe.meth_call rule_library "source"
      [| Js.Unsafe.inject (Js.string name) |]
  in
  Js.Opt.to_option source |> Option.map Js.to_string

let default_text = "if 3 > 0 then (fun x -> x + 1) 2 else (fun x -> fun y -> y*x) 10 3"

let default_rule_machine =
  {|machine SECD
registers S, E, C, D

init S = [], E = [], C = [$prog], D = []
final S = [_], C = [], D = []

rule const: C = Lit(n) :: c, S = s
  => C = c, S = n :: s

rule var: C = Var(x) :: c, E = e, S = s
  => C = c, S = lookup(x, e) :: s

rule lambda: C = Abs(x, b) :: c, E = e, S = s
  => C = c, S = Clos(x, b, e) :: s

rule app: C = App(f, a) :: c
  => C = a :: f :: Ap :: c

rule apply: C = Ap :: c, S = Clos(x, b, e2) :: v :: s, E = e, D = d
  => C = [b], S = [], E = (x, v) :: e2, D = Frame(s, e, c) :: d

rule return: C = [], S = v :: _, D = Frame(s, e, c) :: d
  => C = c, S = v :: s, E = e, D = d|}

let () = 
  Dom_html.window##.onload := Dom_html.handler (fun _ ->
    let doc = Dom_html.document in
    let select = get_el "machine" Dom_html.CoerceTo.select in
    let input = get_el "input" Dom_html.CoerceTo.textarea in
    let rule_machine = get_el "rule-machine" Dom_html.CoerceTo.textarea in
    let rule_program = get_el "rule-program" Dom_html.CoerceTo.textarea in
    let rule_trace = get_el "rule-trace" Dom_html.CoerceTo.input in
    let rule_fuel = get_el "rule-fuel" Dom_html.CoerceTo.input in
    let set_text id s =
      (Dom_html.getElementById id)##.textContent := Js.some (Js.string s)
    in
    let add_machine_option label value =
      let option = Dom_html.createOption doc in
      option##.label := Js.string label;
      option##.value := Js.string value;
      Dom.appendChild option (doc##createTextNode (Js.string label));
      Dom.appendChild select option
    in
    List.iteri
      (fun i (module M : Machine.S) ->
        add_machine_option M.name (string_of_int i))
      machines;
    List.iter
      (fun name ->
        add_machine_option ("Rule: " ^ name) ("rule:" ^ name))
      (saved_rule_names ());
    
    let expr = ref Expression.expr_If in 
    let session = ref (make_session (List.hd machines) !expr) in
    let render () = set_text "state" (!session.view ()) in

    let make_selected_session parsed_expr program_source =
      let selected = Js.to_string select##.value in
      if String.length selected >= 5 && String.sub selected 0 5 = "rule:" then
        let name = String.sub selected 5 (String.length selected - 5) in
        match saved_rule_source name with
        | None -> Error ("Could not load saved rule machine \"" ^ name ^ "\".")
        | Some source ->
            rule_machine##.value := Js.string source;
            make_rule_session source program_source
      else
        match int_of_string_opt selected with
        | None -> Error "Select a valid machine."
        | Some index -> (
            match List.nth_opt machines index with
            | None -> Error "Select a valid machine."
            | Some machine -> Ok (make_session machine parsed_expr))
    in

    let load () = 
      match parse_result (Js.to_string input##.value) with
      | Ok e ->
        expr := e;
        (match make_selected_session e (Js.to_string input##.value) with
        | Ok selected_session ->
            session := selected_session;
            set_text "error" ""
        | Error message -> set_text "error" message)
      | Error m -> set_text "error" ("Parse error: "^m)
    in

    let on_click id f = 
      (Dom_html.getElementById id)##.onclick := 
        Dom_html.handler (fun _ -> f (); render (); Js._true) 
    in
    on_click "load" load;
    on_click "step" (fun () -> !session.step ());
    on_click "run" (fun () -> !session.run ());
    on_click "back" (fun () -> !session.back ());
    on_click "reset" (fun ()-> !session.reset ());
    on_click "rule-run" (fun () ->
      set_text "rule-error" "";
      set_text "rule-output" "";
      match int_of_string_opt (Js.to_string rule_fuel##.value) with
      | None -> set_text "rule-error" "Fuel must be a non-negative integer."
      | Some fuel ->
          match
            Rl.run
              ~machine_source:(Js.to_string rule_machine##.value)
              ~program_source:(Js.to_string rule_program##.value)
              ~trace:(Js.to_bool rule_trace##.checked) ~fuel
          with
          | Ok output -> set_text "rule-output" output
          | Error message -> set_text "rule-error" message);

    select##.onchange := Dom_html.handler (fun _ ->
      load ();
      render ();
      Js._true);
    
    input##.value := Js.string default_text;
    rule_machine##.value := Js.string default_rule_machine;
    rule_program##.value := Js.string "42";
    load ();
    render ();
    Js._true);