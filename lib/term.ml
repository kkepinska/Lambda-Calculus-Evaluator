type lterm =
  | Variable of string
  | App of lterm * lterm
  | Abs of string * lterm
  | Hole 
  | Here of lterm

module StringSet = Set.Make(String)

let counter = ref 0

let fresh_var base =
  incr counter;
  base ^ string_of_int !counter

let rec get_free_vars term =
  match term with
  | Variable x -> StringSet.singleton x
  | App (t1, t2) -> StringSet.union (get_free_vars t1) (get_free_vars t2)
  | Abs (x, body) -> StringSet.remove x (get_free_vars body)
  | Hole -> StringSet.empty
  | Here t -> get_free_vars t

let rec rename x new_x term =
  match term with
  | Variable y -> if y = x then Variable new_x else Variable y
  | App (t1, t2) -> App (rename x new_x t1, rename x new_x t2)
  | Abs (y, body) ->
      if y = x then Abs (x, body)
      else Abs (y, rename x new_x body)
  | Hole -> Hole
  | Here t -> rename x new_x t





let substitute v sub term =
  let free_vars_sub = get_free_vars sub in
  let rec aux t =
    match t with
    | Variable x when x = v -> sub
    | Variable x -> Variable x
    | Abs (x, body) when x = v -> Abs (x, body)
    | Abs (x, body) ->
        if StringSet.mem x free_vars_sub then
          let new_x = fresh_var x in
          let renamed_body = rename x new_x body in
          Abs (new_x, aux renamed_body)
        else Abs (x, aux body)
    | App (t1, t2) -> App (aux t1, aux t2)
    | Hole -> Hole
    | Here t -> aux t
  in
  aux term
  
  
let beta t = 
match t with 
  | (App(Abs(x, body), arg)) ->
    substitute x arg body
  | _ -> t
  
  
  let rec string_of_expr = function
  | Variable x -> x
  | Abs (x, body) -> "\\" ^  x ^ "." ^ string_of_expr body
  | App (t1, t2) -> "(" ^ string_of_expr t1 ^ " " ^ string_of_expr t2 ^ ")"
  | Hole -> " <> "
  | Here l -> " < " ^ string_of_expr l ^ " > "

