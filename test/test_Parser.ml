open OUnit2

open Evaluator_lib.Parser
open Evaluator_lib.Term

let test_cases = [
  ("x", Some (Variable "x"));
  
  ("(/x.x)", Some (Abs ("x", Variable "x")));
  
  ("(/x.(/y.x))", Some (Abs ("x", Abs ("y", Variable "x"))));
  
  ("(x y)", Some (App (Variable "x", Variable "y")));
  
  ("(/f.(/x.(f (f x))))", Some (
    Abs ("f", Abs ("x",
      App (Variable "f", App (Variable "f", Variable "x"))
    ))
  ));

  ("(/x.)", None);
]

let make_test (input, expected) =
  input >:: (fun _ ->
    assert_equal ~printer:(fun x ->
      match x with
      | None -> "None"
      | Some _ -> "Some AST"
    ) expected (parse_input input)
  )

let suite =
  "LambdaParserTestSuite" >::: List.map make_test test_cases

let () =
  run_test_tt_main suite

