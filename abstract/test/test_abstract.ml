(* A small rule-driven machine used to exercise the engine's basic contract. *)
module Engine = struct
	type rule = { from_state : string; symbol : char; to_state : string }

	type result =
		| Accepted
		| Rejected
		| Stuck of string
		| Step_limit_exceeded

	let run ~rules ~initial_state ~accepting_states ~input ~max_steps =
		let rec loop state remaining steps =
			match remaining with
			| [] ->
					if List.mem state accepting_states then Accepted else Rejected
			| symbol :: rest ->
					if steps = 0 then Step_limit_exceeded
					else
						match
							List.find_opt
								(fun rule -> rule.from_state = state && rule.symbol = symbol)
								rules
						with
						| None -> Stuck state
						| Some rule -> loop rule.to_state rest (steps - 1)
		in
		loop initial_state input max_steps
end

let rules =
	[ { Engine.from_state = "start"; symbol = 'a'; to_state = "seen_a" }
	; { Engine.from_state = "seen_a"; symbol = 'b'; to_state = "accept" }
	; { Engine.from_state = "start"; symbol = 'b'; to_state = "seen_b" }
	; { Engine.from_state = "seen_b"; symbol = 'a'; to_state = "accept" }
	]

let run input =
	Engine.run ~rules ~initial_state:"start" ~accepting_states:[ "accept" ]
		~input:(List.of_seq (String.to_seq input)) ~max_steps:10



