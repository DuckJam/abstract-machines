(* Hand-written lexer and recursive-descent parser for the rule language.
   Hand-written so that every error carries an exact line and column.

   machine NAME
   registers A, B, C
   init A = term, B = term
   final A = pattern, ...            (optional)
   rule NAME: A = pattern, ... => A = term, ... [when term]

   Terms:  42   x   _   $prog   Con   Con(t, ...)   prim(t, ...)
           [a, b]   [ ]   h :: t   (a, b)
   Comments start with # and run to the end of the line. *)
open Term

exception Syntax_error of pos * string

type token =
  | LIdent of string
  | UIdent of string
  | Meta of string
  | Num of int
  | Sym of string
  | Underscore
  | Eof

type located = { tok : token; at : pos }

let describe = function
  | LIdent s | UIdent s -> Printf.sprintf "'%s'" s
  | Meta s -> s
  | Num n -> string_of_int n
  | Sym s -> Printf.sprintf "'%s'" s
  | Underscore -> "'_'"
  | Eof -> "end of input"

let keywords = [ "machine"; "registers"; "init"; "final"; "rule"; "when" ]

let tokenize (s : string) : located array =
  let n = String.length s in
  let toks = ref [] in
  let line = ref 1 and bol = ref 0 in
  let pos_at i = { line = !line; col = i - !bol + 1 } in
  let is_lower c = c >= 'a' && c <= 'z' in
  let is_upper c = c >= 'A' && c <= 'Z' in
  let is_digit c = c >= '0' && c <= '9' in
  let is_ident_char c =
    is_lower c || is_upper c || is_digit c || c = '_' || c = '\''
  in
  let push at tok = toks := { tok; at } :: !toks in
  let i = ref 0 in
  while !i < n do
    let c = s.[!i] in
    let at = pos_at !i in
    if c = '\n' then begin
      incr line;
      incr i;
      bol := !i
    end
    else if c = ' ' || c = '\t' || c = '\r' then incr i
    else if c = '#' then begin
      while !i < n && s.[!i] <> '\n' do
        incr i
      done
    end
    else if is_digit c || (c = '-' && !i + 1 < n && is_digit s.[!i + 1]) then begin
      let j = ref (!i + 1) in
      while !j < n && is_digit s.[!j] do
        incr j
      done;
      let text = String.sub s !i (!j - !i) in
      (match int_of_string_opt text with
      | Some k -> push at (Num k)
      | None -> raise (Syntax_error (at, "number too large: " ^ text)));
      i := !j
    end
    else if is_lower c || is_upper c || c = '_' then begin
      let j = ref (!i + 1) in
      let go_on = ref true in
      while !go_on && !j < n do
        if is_ident_char s.[!j] then incr j
        else if
          s.[!j] = '-'
          && !j + 1 < n
          && (is_lower s.[!j + 1] || is_upper s.[!j + 1])
        then j := !j + 2
        else go_on := false
      done;
      let word = String.sub s !i (!j - !i) in
      push at
        (if word = "_" then Underscore
         else if is_upper c then UIdent word
         else LIdent word);
      i := !j
    end
    else if c = '$' then begin
      let j = ref (!i + 1) in
      while !j < n && is_ident_char s.[!j] do
        incr j
      done;
      if !j = !i + 1 then raise (Syntax_error (at, "expected a name after '$'"));
      push at (Meta (String.sub s !i (!j - !i)));
      i := !j
    end
    else if c = ':' && !i + 1 < n && s.[!i + 1] = ':' then begin
      push at (Sym "::");
      i := !i + 2
    end
    else if c = '=' && !i + 1 < n && s.[!i + 1] = '>' then begin
      push at (Sym "=>");
      i := !i + 2
    end
    else if String.contains "()[],=:" c then begin
      push at (Sym (String.make 1 c));
      incr i
    end
    else
      raise (Syntax_error (at, Printf.sprintf "unexpected character '%c'" c))
  done;
  push (pos_at n) Eof;
  Array.of_list (List.rev !toks)

(* A term before we know whether it is a pattern or a template *)
type raw = { d : desc; p : pos }

and desc =
  | RWild
  | RId of string
  | RInt of int
  | RBool of bool
  | RCon of string * raw list
  | RCall of string * raw list

let fail at msg = raise (Syntax_error (at, msg))

let rec to_pattern (r : raw) : pattern =
  match r.d with
  | RWild -> PWild
  | RId x ->
      if String.length x > 0 && x.[0] = '$' then
        fail r.p (x ^ " can only be used in init")
      else PVar x
  | RInt n -> PInt n
  | RBool b -> PBool b
  | RCon (c, rs) -> PCon (c, List.map to_pattern rs)
  | RCall (f, _) ->
      fail r.p
        (Printf.sprintf
           "%s(...) is a primitive call and cannot appear in a pattern" f)

let rec to_template (r : raw) : template =
  match r.d with
  | RWild -> fail r.p "'_' cannot appear on the right-hand side"
  | RId x -> TVar x
  | RInt n -> TInt n
  | RBool _ -> fail r.p "boolean literals can only appear in patterns"
  | RCon (c, rs) -> TCon (c, List.map to_template rs)
  | RCall (f, rs) -> TCall (f, List.map to_template rs)

let parse_machine (src : string) : machine_def =
  let toks = tokenize src in
  let idx = ref 0 in
  let peek () = toks.(!idx) in
  let advance () = if !idx < Array.length toks - 1 then incr idx in
  let expect_sym s =
    let t = peek () in
    if t.tok = Sym s then advance ()
    else
      fail t.at
        (Printf.sprintf "expected '%s' but found %s" s (describe t.tok))
  in
  let is_kw k = (peek ()).tok = LIdent k in
  let expect_kw k =
    let t = peek () in
    if t.tok = LIdent k then advance ()
    else
      fail t.at
        (Printf.sprintf "expected '%s' but found %s" k (describe t.tok))
  in
  let name () =
    let t = peek () in
    match t.tok with
    | LIdent s | UIdent s ->
        advance ();
        s
    | _ ->
        fail t.at
          (Printf.sprintf "expected a name but found %s" (describe t.tok))
  in
  let rec term () : raw =
    let hd = atom () in
    let t = peek () in
    match t.tok with
    | Sym "::" ->
        advance ();
        let tl = term () in
        { d = RCon ("Cons", [ hd; tl ]); p = t.at }
    | _ -> hd
  and atom () : raw =
    let t = peek () in
    match t.tok with
    | Num n ->
        advance ();
        { d = RInt n; p = t.at }
    | Underscore ->
        advance ();
        { d = RWild; p = t.at }
    | Meta m ->
        advance ();
        { d = RId m; p = t.at }
    | LIdent f when List.mem f keywords ->
        fail t.at
          (Printf.sprintf "unexpected keyword '%s' where a term was expected" f)
    | LIdent "true" ->
        advance ();
        { d = RBool true; p = t.at }
    | LIdent "false" ->
        advance ();
        { d = RBool false; p = t.at }
    | LIdent f ->
        advance ();
        if (peek ()).tok = Sym "(" then begin
          advance ();
          let args = comma_list ")" in
          { d = RCall (f, args); p = t.at }
        end
        else { d = RId f; p = t.at }
    | UIdent c ->
        advance ();
        if (peek ()).tok = Sym "(" then begin
          advance ();
          let args = comma_list ")" in
          { d = RCon (c, args); p = t.at }
        end
        else { d = RCon (c, []); p = t.at }
    | Sym "[" ->
        advance ();
        let items = comma_list "]" in
        List.fold_right
          (fun h tl -> { d = RCon ("Cons", [ h; tl ]); p = h.p })
          items
          { d = RCon ("Nil", []); p = t.at }
    | Sym "(" -> (
        advance ();
        let items = comma_list ")" in
        match items with
        | [ x ] -> x
        | [ a; b ] -> { d = RCon ("Pair", [ a; b ]); p = t.at }
        | [] -> fail t.at "empty parentheses"
        | _ ->
            fail t.at
              "tuples have at most two components; nest them, e.g. (a, (b, c))")
    | _ ->
        fail t.at
          (Printf.sprintf "expected a term but found %s" (describe t.tok))
  and comma_list close : raw list =
    if (peek ()).tok = Sym close then begin
      advance ();
      []
    end
    else begin
      let first = term () in
      let rec more acc =
        let t = peek () in
        match t.tok with
        | Sym "," ->
            advance ();
            more (term () :: acc)
        | Sym c when c = close ->
            advance ();
            List.rev acc
        | _ ->
            fail t.at
              (Printf.sprintf "expected ',' or '%s' but found %s" close
                 (describe t.tok))
      in
      more [ first ]
    end
  in
  (* REG = term, REG = term, ... *)
  let assign_list conv =
    let one () =
      let t = peek () in
      match t.tok with
      | (LIdent reg | UIdent reg) when not (List.mem reg keywords) ->
          advance ();
          expect_sym "=";
          (reg, conv (term ()))
      | _ ->
          fail t.at
            (Printf.sprintf "expected a register name (like S = ...) but found %s"
               (describe t.tok))
    in
    let first = one () in
    let rec more acc =
      if (peek ()).tok = Sym "," then begin
        advance ();
        more (one () :: acc)
      end
      else List.rev acc
    in
    more [ first ]
  in
  let mpos = (peek ()).at in
  expect_kw "machine";
  let mname = name () in
  expect_kw "registers";
  let registers =
    let first = name () in
    let rec more acc =
      if (peek ()).tok = Sym "," then begin
        advance ();
        more (name () :: acc)
      end
      else List.rev acc
    in
    more [ first ]
  in
  let ipos = (peek ()).at in
  expect_kw "init";
  let init = assign_list to_template in
  let fpos = (peek ()).at in
  let final =
    if is_kw "final" then begin
      advance ();
      assign_list to_pattern
    end
    else []
  in
  let rec parse_rules acc =
    if is_kw "rule" then begin
      let at = (peek ()).at in
      advance ();
      let rname = name () in
      expect_sym ":";
      let lhs = assign_list to_pattern in
      expect_sym "=>";
      let rhs = assign_list to_template in
      let guard =
        if is_kw "when" then begin
          advance ();
          Some (to_template (term ()))
        end
        else None
      in
      parse_rules ({ name = rname; lhs; rhs; guard; rpos = at } :: acc)
    end
    else List.rev acc
  in
  let rules = parse_rules [] in
  let t = peek () in
  if t.tok <> Eof then
    fail t.at
      (Printf.sprintf "expected 'rule' or end of input but found %s"
         (describe t.tok));
  { name= mname; registers; init; final; rules; mpos; ipos; fpos }