#use "interp.ml"

let tests_passed : string list ref = ref []
let tests_failed : string list ref = ref []

let record_test_result label passed =
  if passed then tests_passed := label :: !tests_passed
  else tests_failed := label :: !tests_failed

let test_equals label expected got =
  if expected = got then record_test_result label true
  else record_test_result label false

let test_throws label f =
  match try Some (f ()) with _ -> None with
  | None -> record_test_result label true
  | Some _ -> record_test_result label false

(* shorthand *)
let e_num n = Expr.ENumLit n
let e_bool b = Expr.EBoolLit b
let e_triv = Expr.ETriv
let e_var x = Expr.EVar x
let e_quote e = Expr.EQuote e
let e_unquote e = Expr.EUnquote e
let e_cont e = Expr.ECont e
let e_prjL e = Expr.EPrjL e
let e_prjR e = Expr.EPrjR e
let e_envget = Expr.EEnvGet
let e_envlookup x e_env = Expr.EEnvLookup (x, e_env)
let e_fun x body = Expr.EFun (Simple, x, None, body)
let e_rfun x body = Expr.EFun (Reflective, x, None, body)
let plus l r = Expr.EBinOp (l, Expr.OpPlus, r)
let minus l r = Expr.EBinOp (l, Expr.OpMinus, r)
let times l r = Expr.EBinOp (l, Expr.OpTimes, r)
let ap f a = Expr.EBinOp (f, Expr.OpAp, a)
let e_let x def body = Expr.ELet (x, None, def, body)
let e_if cond e_then e_else = Expr.EIf (cond, e_then, e_else)
let v_num n = Value.VNumLit n
let v_bool b = Value.VBoolLit b
let v_triv = Value.VTriv
let v_expr e = Value.VExpr e
let to_expr v = Value.to_expr v
let empty = Env.empty
let extend x v env = Env.extend x v env
let lookup x env = Env.lookup x env
let v_env env = Value.VEnv env
let run e = eval e empty Cont.identity
let run_in e env = eval e env Cont.identity
let callcc e = Expr.ECallCC e

(* Tests *)

let () =
  test_equals "quote of num literal"
    (v_expr (e_num 590))
    (run (e_quote (e_num 590)))

let () =
  test_equals "quote of var: no lookup"
    (v_expr (e_var "x"))
    (run (e_quote (e_var "x")))

let () =
  test_equals "quote of nested expression"
    (v_expr (plus (e_num 1) (e_num 2)))
    (run (e_quote (plus (e_num 1) (e_num 2))))

let () =
  test_equals "nested quote"
    (v_expr (e_quote (e_num 5)))
    (run (e_quote (e_quote (e_num 5))))

let () =
  test_equals "unquote of quoted num" (v_num 3)
    (run (e_unquote (e_quote (e_num 3))))

let () =
  test_equals "unquote of quoted addition" (v_num 3)
    (run (e_unquote (e_quote (plus (e_num 1) (e_num 2)))))

let () =
  test_throws "unquote of non-VExpr throws" (fun () ->
      run (e_unquote (e_num 5)))

let () =
  let e = plus (e_num 1) (e_num 2) in
  test_equals "VExpr to_expr round trip" (e_quote e) (to_expr (v_expr e))

let () =
  test_throws "unquote of quoted free var raises" (fun () ->
      run (e_unquote (e_quote (e_var "x"))))

(* a function that takes a quoted expr and evals it *)
let () =
  test_equals "function over quoted expr" (v_num 10)
    (run
       (ap
          (e_fun "e" (e_unquote (e_var "e")))
          (e_quote (plus (e_num 3) (e_num 7)))))

(* env tests *)

let () = test_equals "envget empty" (v_env empty) (run e_envget)

let () =
  test_equals "envget with binding"
    (v_env (extend "x" (v_num 5) empty))
    (run_in e_envget (extend "x" (v_num 5) empty))

let () =
  test_equals "env lookup finds binding" (v_bool true)
    (run_in (e_envlookup "x" e_envget) (extend "x" (v_num 5) empty))

let () =
  test_equals "env lookup doesn't find unbound var" (v_bool false)
    (run_in (e_envlookup "x" e_envget) empty)

(* let x = 1 in let f = fun y => x in let x = 590 in f () *)
let () =
  test_equals "closure captures env at definition" (v_num 1)
    (run
       (e_let "x" (e_num 1)
          (e_let "f"
             (e_fun "y" (e_var "x"))
             (e_let "x" (e_num 590) (ap (e_var "f") e_triv)))))

let () =
  test_equals "unquote uses current env" (v_num 5)
    (run (e_let "x" (e_num 5) (e_unquote (e_quote (e_var "x")))))

(* reflective procedure tests *)
let () =
  test_equals "rfun ignores meta" (v_num 1)
    (run (ap (e_rfun "meta" (e_num 1)) (e_num 590)))

let () =
  test_equals "rfun acts as quote"
    (v_expr (plus (e_num 1) (e_num 2)))
    (run
       (ap (e_rfun "meta" (e_prjL (e_var "meta"))) (plus (e_num 1) (e_num 2))))

let () =
  test_equals "rfun invokes cont" (v_num 591)
    (run
       (plus (e_num 1)
          (ap
             (e_rfun "meta" (ap (e_prjR (e_prjR (e_var "meta"))) (e_num 590)))
             e_triv)))

(* cont *)

let () =
  test_equals "rfun invokes cont" (v_num 590)
    (run
       (ap
          (e_rfun "meta"
             (e_cont (ap (e_prjR (e_prjR (e_var "meta"))) (e_num 590))))
          e_triv))

(* callcc *)
let () =
  test_equals "callcc early exit" (v_num 7)
    (run
       (callcc
          (e_fun "k"
             (e_let "_" (e_cont (ap (e_var "k") (e_num 7))) (e_num 590)))))

let () =
  test_equals "callcc return from let" (v_num 7)
    (run
       (e_let "result"
          (callcc
             (e_fun "k"
                (e_let "_" (e_cont (ap (e_var "k") (e_num 7))) (e_num 0))))
          (plus (e_var "result") (e_num 0))))

(* ------------------------------------------------------------------ *)
let passed = List.length !tests_passed
let failed = List.length !tests_failed
let total = passed + failed

let () =
  Printf.printf "TEST RESULTS:\n";
  Printf.printf "Passed %d/%d tests --------------------- \n" passed total;
  List.iter (Printf.printf "✓ %s\n") (List.rev !tests_passed);
  if failed > 0 then (
    Printf.printf "Failed %d/%d tests ------------------- \n" failed total;
    List.iter (Printf.printf "✕ %s\n") (List.rev !tests_failed))
  else Printf.printf "All tests passed!\n"
