open OUnit2
open Term
open Evaluator   (* moduł z Twoim evaluator.ml *)

(* Kilka podstawowych termów do testów *)
let id    = Abs("x", Var "x")
let tru   = Abs("x", Abs("y", Var "x"))
let fls   = Abs("x", Abs("y", Var "y"))
let one   = Abs("f", Abs("x", App(Var "f", Var "x")))
let two   = Abs("f", Abs("x", App(Var "f", App(Var "f", Var "x"))))
let three = Abs("f", Abs("x", App(Var "f", App(Var "f", App(Var "f", Var "x")))))

(* Helper, by testy były czytelne *)
let prim t = string_of_expr t

(* 1. Testowanie putInHole *)
let test_putInHole _ =
  let ctx = App(Abs("x", Hole), Var "z") in
  let filled = putInHole ctx (Var "y") in
  let expected = App(Abs("x", Var "y"), Var "z") in
  assert_equal ~printer:prim expected filled

(* 2. Testowanie build *)
let test_build _ =
  (* Mamy drzewo kontekstów: [λx.[·] ; λy.[·]] *)
  let ctxts = [Abs("x", Hole); Abs("y", Hole)] in
  let built = build ctxts in
  (* oczekujemy λx.λy.[·] *)
  let expected = Abs("x", Abs("y", Hole)) in
  assert_equal ~printer:prim expected built

(* 3. Testowanie putInContext / plugInContext *)
let test_context_manipulations _ =
  let c = [Abs("x", Hole); Abs("y", Hole)] in
  let e = Var "v" in
  let here = putInContext c e in
  (* putInContext → wypełnia pierwszy kontekst Here e, a potem build *)
  let manual = build [Abs("x", Abs("y", Here e))] in
  assert_equal ~printer:prim manual here;
  let plugged = plugInContext c e in
  let manual2 = build [Abs("x", Abs("y", e))] in
  assert_equal ~printer:prim manual2 plugged

(* 4. Testowanie tsub_none *)
let test_tsub_none _ =
  let result = tsub_none [] (App(id, tru)) in
  (* (λx.x) true → true *)
  assert_equal ~printer:prim tru result

(* 5. Normal-order: redukcja aż do abstrakcji *)
let test_normalOrderUntilAbs _ =
  let term = App(id, one) in
  let r = normalOrderEvaluateUntillAbs tsub_none [] term in
  (* (λx.x) one → one *)
  assert_equal ~printer:prim one r

(* 6. Normal-order pełna redukcja *)
let test_normalOrderEvaluate _ =
  (* (tru one two) → one *)
  let term = App(App(tru, one), two) in
  let r = normalOrderEvaluate tsub_none [] term in
  assert_equal ~printer:prim one r

(* 7. Eager-order pełna redukcja *)
let test_eagerEvaluate _ =
  (* (tru one two) → one *)
  let term = App(App(tru, one), two) in
  let r = eagerEvaluate tsub_none [] term in
  assert_equal ~printer:prim one r

(* 8. Sprawdzenie, że normal-order i eager zwracają to samo *)
let test_normal_vs_eager _ =
  let complex = App(App(tru, two), three) in
  let n = normalOrderEvaluate tsub_none [] complex in
  let e = eagerEvaluate      tsub_none [] complex in
  assert_equal ~printer:prim n e

let suite = "Evaluator Test Suite" >::: [
  "test_putInHole"             >:: test_putInHole;
  "test_build"                 >:: test_build;
  "test_context_manipulations" >:: test_context_manipulations;
  "test_tsub_none"             >:: test_tsub_none;
  "test_normalOrderUntilAbs"   >:: test_normalOrderUntilAbs;
  "test_normalOrderEvaluate"   >:: test_normalOrderEvaluate;
  "test_eagerEvaluate"         >:: test_eagerEvaluate;
  "test_normal_vs_eager"       >:: test_normal_vs_eager;
]

let () =
  run_test_tt_main suite

