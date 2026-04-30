#use "typecheck.ml"

let tests_passed : string list ref = ref []
let tests_failed : string list ref = ref []

let record_test_result label passed =
  if passed then tests_passed := label :: !tests_passed
  else tests_failed := label :: !tests_failed

let test_equals label expected got =
  if expected = got then record_test_result label true
  else record_test_result label false

let empty = Ctx.empty
let extend x ty ctx = Ctx.extend x ty ctx

(* shorthand *)
let e_num n = Expr.ENumLit n
let e_var x = Expr.EVar x
let e_quote e = Expr.EQuote e
let e_unquote e = Expr.EUnquote e
let e_envget = Expr.EEnvGet
let e_callcc e = Expr.ECallCC e
let e_cont e = Expr.ECont e
let e_prjL e = Expr.EPrjL e
let e_fun x body = Expr.EFun (EvalKind.Simple, x, None, body)
let e_afun x ty body = Expr.EFun (EvalKind.Simple, x, Some ty, body)
let e_rfun x body = Expr.EFun (EvalKind.Reflective, x, None, body)
let e_rafun x ty body = Expr.EFun (EvalKind.Reflective, x, Some ty, body)
let plus l r = Expr.EBinOp (l, Expr.OpPlus, r)
let t_num = Typ.Num
let t_bool = Typ.Bool
let t_unit = Typ.Unit
let t_expr = Typ.Expr
let t_env = Typ.Env
let t_cont = Typ.Cont
let arr a b = Typ.Arrow (a, b)
let prod a b = Typ.Prod (a, b)
let meta_ty = prod t_expr (prod t_env t_cont)

(* syn tests *)

let () =
  test_equals "quote of num literal synthesizes to expr" (Some t_expr)
    (syn empty (e_quote (e_num 590)))

let () =
  test_equals "quote of free var synthesizes to expr" (Some t_expr)
    (syn empty (e_quote (e_var "unbound")))

let () =
  test_equals "quote of nested expression synthesizes to expr" (Some t_expr)
    (syn empty (e_quote (plus (e_num 1) (e_num 2))))

let () =
  test_equals "quote of quote synthesizes to expr" (Some t_expr)
    (syn empty (e_quote (e_quote (e_num 5))))

let () =
  test_equals "unquote of expr synthesizes to unit" (Some t_unit)
    (syn empty (e_unquote (e_quote (e_num 3))))

let () =
  test_equals "unquote of non-expr synthesizes to none" None
    (syn empty (e_unquote (e_num 5)))

let () =
  test_equals "envget synthesizes to env" (Some t_env) (syn empty e_envget)

let () =
  test_equals "callcc with cont arrow synthesizes to num" (Some t_num)
    (syn empty (e_callcc (e_afun "k" t_cont (e_num 7))))

let () =
  test_equals "callcc with noncont arrow synthesizes to none" None
    (syn empty (e_callcc (e_afun "k" t_num (e_num 0))))

let () =
  test_equals "rfun synthesizes to meta_ty->Num"
    (Some (arr meta_ty t_num))
    (syn empty (e_rfun "meta" (e_num 1)))

(* ana tests *)

let () =
  test_equals "quote analyzes to expr" true
    (ana empty (e_quote (e_num 590)) t_expr)

let () =
  test_equals "quote doesn't analyze to num" false
    (ana empty (e_quote (e_num 590)) t_num)

let () =
  test_equals "quote of free var analyzes to expr" true
    (ana empty (e_quote (e_var "unbound")) t_expr)

let () =
  test_equals "unquote analyzes to unit" true
    (ana empty (e_unquote (e_quote (e_num 3))) t_unit)

let () =
  test_equals "unquote of non-expr doesn't analyze to unit" false
    (ana empty (e_unquote (e_num 5)) t_unit)

let () =
  test_equals "unquote of expr doesn't analyze to num" false
    (ana empty (e_unquote (e_quote (e_num 3))) t_num)

let () = test_equals "envget analyzes to env" true (ana empty e_envget t_env)

let () =
  test_equals "envget doesn't analyze to num" false (ana empty e_envget t_num)

let () =
  test_equals "callcc with cont arrow analyzes to num" true
    (ana empty (e_callcc (e_afun "k" t_cont (e_num 7))) t_num)

let () =
  test_equals "callcc with non-Cont arrow doesn't analyze to num" false
    (ana empty (e_callcc (e_afun "k" t_num (e_num 0))) t_num)

let () =
  test_equals "cont of cont var analyzes to unit" true
    (ana (extend "k" t_cont empty) (e_cont (e_var "k")) t_unit)

let () =
  test_equals "cont of cont var doesn't analyze to num" false
    (ana (extend "k" t_cont empty) (e_cont (e_var "k")) t_num)

let () =
  test_equals "rfun analyzes to meta_ty->Num" true
    (ana empty (e_rfun "meta" (e_num 1)) (arr meta_ty t_num))

let () =
  test_equals "rfun analyzes to meta_ty->Expr" true
    (ana empty (e_rfun "meta" (e_prjL (e_var "meta"))) (arr meta_ty t_expr))

let () =
  test_equals "rfun doesn't analyze to wrong type" false
    (ana empty (e_rfun "meta" (e_num 1)) (arr t_num t_num))

let () =
  test_equals "rfun with explicit annotation analyzes to correct type" true
    (ana empty (e_rfun "meta" (e_num 1)) (arr meta_ty t_num))

(* ------------------------------------------------------------------ *)
let passed = List.length !tests_passed
let failed = List.length !tests_failed
let total = passed + failed

let () =
  Printf.printf "TEST RESULTS:\n";
  Printf.printf "Passed %d/%d tests --------------------- \n" passed total;
  List.iter (Printf.printf "✓ %s\n") (List.rev !tests_passed);
  if failed > 0 then begin
    Printf.printf "Failed %d/%d tests ------------------- \n" failed total;
    List.iter (Printf.printf "✕ %s\n") (List.rev !tests_failed)
  end
  else Printf.printf "All tests passed!\n"
