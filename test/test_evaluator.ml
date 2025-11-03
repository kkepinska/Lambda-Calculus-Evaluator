open OUnit2
open Evaluator_lib.Evaluator
open Evaluator_lib.Term

let id    = Abs("x", Variable "x")
let tru   = Abs("x", Abs("y", Variable "x"))
let one   = Abs("f", Abs("x", App(Variable "f", Variable "x")))
let two   = Abs("f", Abs("x", App(Variable "f", App(Variable "f", Variable "x"))))
let three = Abs("f", Abs("x", App(Variable "f", App(Variable "f", App(Variable "f", Variable "x")))))
let five  = Abs("f", Abs("x", App(Variable "f", App(Variable "f", App(Variable "f", App(Variable "f", App(Variable "f", Variable "x")))))))

let prim t = string_of_expr t

let add = Abs("m", Abs("n", Abs("f", Abs("x",
  App(App(Variable "m", Variable "f"), App(App(Variable "n", Variable "f"), Variable "x"))))))

let test_putInHole _ =
  let ctx = App(Abs("x", Hole), Variable "z") in
  let filled = putInHole ctx (Variable "y") in
  let expected = App(Abs("x", Variable "y"), Variable "z") in
  assert_equal ~printer:prim expected filled

let test_build _ =
  let ctxts = [Abs("x", Hole); Abs("y", Hole)] in
  let built = build ctxts in
  let expected = Abs("y", Abs("x", Hole)) in
  assert_equal ~printer:prim expected built

let test_context_manipulations _ =
  let c = [Abs("x", Hole); Abs("y", Hole)] in
  let e = Variable "v" in
  let here = putInContext c e in
  let manual = Abs("y", Abs("x", Here (Variable "v"))) in
  assert_equal ~printer:prim manual here;
  let plugged = plugInContext c e in
  let manual2 = Abs("y", Abs("x", (Variable "v"))) in
  assert_equal ~printer:prim manual2 plugged

let test_tsub_none _ =
  let result = tsub_none [] (App(id, tru)) in
  assert_equal ~printer:prim tru result

let test_normalOrderUntilAbs _ =
  let term = App(id, one) in
  let r = normalOrderEvaluateUntillAbs tsub_none [] term in
  assert_equal ~printer:prim one r

let test_normalOrderEvaluate _ =
  let term = App(App(tru, one), two) in
  let r = normalOrderEvaluate tsub_none [] term in
  assert_equal ~printer:prim one r

let test_eagerEvaluate _ =
  let term = App(App(tru, one), two) in
  let r = eagerEvaluate tsub_none [] term in
  assert_equal ~printer:prim one r

let test_add_2_3 _ =
  let term = App(App(add, two), three) in
  let result = normalOrderEvaluate tsub_none [] term in
  assert_equal ~printer:prim five result

let suite = "Evaluator Test Suite" >::: [
  "test_putInHole"             >:: test_putInHole;
  "test_build"                 >:: test_build;
  "test_context_manipulations" >:: test_context_manipulations;
  "test_tsub_none"             >:: test_tsub_none;
  "test_normalOrderUntilAbs"   >:: test_normalOrderUntilAbs;
  "test_normalOrderEvaluate"   >:: test_normalOrderEvaluate;
  "test_eagerEvaluate"         >:: test_eagerEvaluate;
  "test_add_2_3"               >:: test_add_2_3;
]

let () =
  run_test_tt_main suite

