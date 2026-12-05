open Js_of_ocaml

let result_json = function
  | Ok output ->
      `Assoc [ ("ok", `Bool true); ("output", `String output) ]
  | Error error ->
      `Assoc [ ("ok", `Bool false); ("error", `String error) ]

let () =
  Js.export "abstractRuleMachines"
    (object%js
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
