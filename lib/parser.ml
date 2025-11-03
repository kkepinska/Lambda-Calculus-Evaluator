open Term

type 'a parser = Parser of (string -> (('a * string) list))

let parse (Parser p) str = p str

let parse_pred pred = Parser
  (fun input ->
    if input = "" then []
    else
      let c = input.[0] in
      if pred c then
        let tail = String.sub input 1 (String.length input - 1) in
        [(c, tail)]
      else
        []
  )

let (>>=) (Parser p) f = 
  Parser (fun input ->
    let results = p input in
    List.concat (List.map (fun (v, rest) -> let Parser q = f v in q rest) results)
  )

let return x =  Parser (fun input -> [(x, input)])

let (<|>) (Parser p) (Parser q) = Parser (
  fun input ->
  let result = p input in
  if result = [] then q input 
  else result
  
  )

let rec many p =
  let Parser p' = (p >>= fun x -> many p >>= fun y -> return (x :: y)) <|> return [] in
  Parser p'

 

let parse_alpha = parse_pred (fun c -> c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z')
let parse_alphanum = parse_pred (fun c -> (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')) 

let parse_variable () : lterm parser=
  parse_alpha >>= fun x ->
  many parse_alphanum >>= fun y ->
  return (Variable (String.of_seq (List.to_seq (x :: y))))

let parse_variable_to_string () : string parser=
  parse_alpha >>= fun x ->
  many parse_alphanum >>= fun y ->
  return (String.of_seq (List.to_seq (x :: y)))

let rec parse_term () : lterm parser=
  let parser_app : lterm parser=
    parse_pred ((=) '(') >>= fun _ ->
    parse_term () >>= fun t1 ->
    parse_pred ((=) ' ') >>= fun _ ->
    parse_term () >>= fun t2 ->
    parse_pred ((=) ')') >>= fun _ ->
    return (App (t1, t2))
  in 
  let parser_abs : lterm parser=
    parse_pred ((=) '(') >>= fun _ ->
    parse_pred ((=) '/') >>= fun _ ->
    parse_variable_to_string () >>= fun v ->
    parse_pred ((=) '.') >>= fun _ ->
    parse_term () >>= fun t ->
    parse_pred ((=) ')') >>= fun _ ->
    return (Abs (v, t))
  in 
   parse_variable () <|> parser_abs <|> parser_app



let parse_input (input : string) : lterm option =
  match parse (parse_term ()) input with
  | [(term, "")] -> Some term          (* Successfully parsed everything *)
  | _ -> None                          (* Failed or incomplete parse *)
