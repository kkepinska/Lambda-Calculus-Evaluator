open Term


let rec putInHole term x = 
  match term with 
  | Hole -> x 
  | Abs(s, t) -> Abs(s, putInHole t x)
  | App(t1, t2) -> App((putInHole t1 x), (putInHole t2 x))
  | _ -> term

let build c =
  let rec build' acc c = 
  match c with
  | [] -> acc 
  | h::t -> build' (putInHole acc h) t 
  in 
  build' Hole (List.rev c)

let putInContext c e = 
  match c with 
  | h::t -> build ((putInHole h (Here e))::t)
  | _ -> (Here e)

let plugInContext c e =
  match c with 
  | h::t -> build ((putInHole h e)::t)
  | _ -> e

let key () = flush stdout; input_char stdin
let tsub_step context t = 
  print_string (">" ^ string_of_expr (putInContext context t) ^ "\n");
  let t' = beta t in 
  print_string ("<" ^ string_of_expr (putInContext context t') ^ "\n");
  print_string ("=" ^ string_of_expr (plugInContext context t') ^ "\n");
  t'
  
  
let tsub_inter context t = 
  print_string (">" ^ string_of_expr (putInContext context t) ^ "\n");
  ignore(key ());
  let t' = beta t in 
  print_string ("<" ^ string_of_expr (putInContext context t') ^ "\n");
  ignore(key ());
  print_string ("=" ^ string_of_expr (plugInContext context t') ^ "\n");
  ignore(key ());
  t'

let tsub_none _context t = beta t


let normalOrderEvaluateUntillAbs sub context term =
  let rec nOE2 context term = 
      match term with
      | App (f, a) ->
          let f' = nOE2 (App(Hole, a)::context) f in
          (match f' with
           | Abs (_, _) -> nOE2 context (sub context (App(f', a)))
           | _             -> App(f', a))
    
      | _ -> term
  in nOE2 context term


let normalOrderEvaluate sub context term =
  let rec nOE context term = 
      match term with
      | App (f, a) ->
          let f' = normalOrderEvaluateUntillAbs sub (App(Hole, a)::context) f in
          (match f' with
           | Abs _ -> nOE context (sub context (App(f', a)))
           | _             -> 
             let f'' = nOE (App(Hole, a)::context) f' in 
             App(f'', nOE (App(f'', Hole)::context) a))
      | Abs(x, body) -> Abs(x, nOE (Abs(x , Hole)::context) body)
      | _ -> term
  in nOE context term


let eagerEvaluate sub context term =
  let rec eGE context term = 
      match term with
      | App (f, a) ->
          let f' = eGE (App(Hole, a)::context) f in
          (match f' with
           | Abs _ -> 
               let a' = eGE (App(f', Hole)::context) a in
               eGE context (sub context (App(f', a')))
           | _             ->
             let f'' = eGE (App(Hole, a)::context) f' in 
             App(f'', eGE (App(f'', Hole)::context) a))
      | Abs(x, body) -> Abs(x, eGE (Abs(x , Hole)::context) body)
      | _ -> term
  in eGE context term
