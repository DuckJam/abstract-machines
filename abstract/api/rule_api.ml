open Js_of_ocaml

let result_json = function
  | Ok output ->
      `Assoc [ ("ok", `Bool true); ("output", `String output) ]
  | Error error ->
      `Assoc [ ("ok", `Bool false); ("error", `String error) ]

let view_json view =
  `Assoc
    [
      ( "registers",
        `List
          (List.map
             (fun register ->
               `Assoc
                 [
                   ("name", `String register.Rl.name);
                   ( "items",
                     `List
                       (List.map (fun item -> `String item) register.Rl.items)
                   );
                 ])
             view.Rl.registers) );
      ("final", `Bool view.Rl.final);
      ( "error",
        match view.Rl.error with
        | None -> `Null
        | Some message -> `String message );
      ("steps", `Int view.Rl.steps);
    ]

let view_string session =
  Rl.session_view session |> view_json |> Yojson.Basic.to_string

let js_of_session session =
  object%js
    method step =
      ignore (Rl.advance session);
      Js.string (view_string session)

    method back =
      Rl.back session;
      Js.string (view_string session)

    method run =
      ignore (Rl.run_session session ~trace:false ~fuel:100_000);
      Js.string (view_string session)

    method reset =
      Rl.reset session;
      Js.string (view_string session)

    method view = Js.string (view_string session)
  end

let () =
  Js.export "abstractRuleMachines"
    (object%js
      method create
          (machine_source : Js.js_string Js.t)
          (program_source : Js.js_string Js.t) =
        match
          Rl.create
            ~machine_source:(Js.to_string machine_source)
            ~program_source:(Js.to_string program_source)
        with
        | Ok session ->
            object%js
              method session = Js.some (js_of_session session)
              method error = Js.null
            end
        | Error message ->
            object%js
              method session = Js.null
              method error = Js.some (Js.string message)
            end

      method run
          (machine_source : Js.js_string Js.t)
          (program_source : Js.js_string Js.t)
          (trace : bool) (fuel : int) =
        Rl.run
          ~machine_source:(Js.to_string machine_source)
          ~program_source:(Js.to_string program_source)
          ~trace ~fuel
        |> result_json |> Yojson.Basic.to_string |> Js.string
    end)
