open Evaluator_lib.Evaluator
open Evaluator_lib.Parser
open Evaluator_lib.Term


type mode =
  | Interactive
  | Step
  | Result

type strategy =
  | NormalOrder
  | Eager

let parse_mode = function
  | "interactive" -> Interactive
  | "step"        -> Step
  | "result"      -> Result
  | s             -> invalid_arg ("Unknown mode: " ^ s)

let parse_strategy = function
  | "NormalOrder" -> NormalOrder
  | "Eager"       -> Eager
  | s             -> invalid_arg ("Unknown strategy: " ^ s)




let rec loop () =
  print_string "/> ";
  match read_line () with
  | exception End_of_file ->
      print_newline (); exit 0

  | line ->
      if line = "" then
        loop ()
      else
        match String.split_on_char ':' line with
        | [mstr; sstr; tstr] ->
            begin
              try
                let mode  = parse_mode mstr in
                let strat = parse_strategy sstr in
                match parse_input tstr with
                | None ->
                    prerr_endline "Parse error on term"; loop ()

                | Some term ->
                    (* Dispatch on mode and strategy *)
                    begin match mode, strat with
                      (* Evaluate to normal form *)
                      | Interactive, NormalOrder ->
                          let v = normalOrderEvaluate tsub_inter [] term in
                          print_endline (string_of_expr v)

                      | Interactive, Eager ->
                          let v = eagerEvaluate tsub_inter [] term in
                          print_endline (string_of_expr v)
            

                      (* Show each intermediate step *)
                      | Step, NormalOrder ->
                          let v = normalOrderEvaluate tsub_step [] term in
                          print_endline (string_of_expr v)
                          

                      | Step, Eager ->
                          let v = eagerEvaluate tsub_step [] term in
                          print_endline (string_of_expr v)

                      | Result, NormalOrder ->
                          let v = normalOrderEvaluate tsub_none [] term in
                          print_endline (string_of_expr v)
                    
                      | Result, Eager ->
                          let v = eagerEvaluate tsub_none [] term in
                          print_endline (string_of_expr v)
                    end;
                    loop ()

              with
              | Invalid_argument msg ->
                  prerr_endline ("Parsing error: " ^ msg); loop ()
            end

        | _ ->
            prerr_endline "Usage: (interactive|step|result):(NormalOrder|Eager):<term>";
            loop ()
;;

let () = loop ()

