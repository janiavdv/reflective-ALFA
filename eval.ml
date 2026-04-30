#use "types.ml"

#use "interp.ml"

let e_num n = Expr.ENumLit n
let e_bool b = Expr.EBoolLit b
let e_var x = Expr.EVar x
let e_unquote e = Expr.EUnquote e
let e_prjL e = Expr.EPrjL e
let e_prjR e = Expr.EPrjR e
let e_fun x body = Expr.EFun (Simple, x, None, body)
let e_rfun x body = Expr.EFun (Reflective, x, None, body)
let times l r = Expr.EBinOp (l, Expr.OpTimes, r)
let ap f a = Expr.EBinOp (f, Expr.OpAp, a)
let gt l r = Expr.EBinOp (l, Expr.OpGt, r)
let e_let x def body = Expr.ELet (x, None, def, body)
let e_if cond e_then e_else = Expr.EIf (cond, e_then, e_else)
let e_envlookup x env = Expr.EEnvLookup (x, env)
let e_callcc e = Expr.ECallCC e
let run e = eval e Env.empty Cont.identity

(* 1. lazy evaluation in reflective ALFA 
  rfun meta -> 
    let arg = meta.fst in
      if x > 0 
        then cont (unquote arg) 
        else cont 0
*)
let lazy_if_positive =
  e_rfun "meta"
    (e_let "arg"
       (e_prjL (e_var "meta"))
       (e_if (gt (e_var "x") (e_num 0)) (e_unquote (e_var "arg")) (e_num 0)))

let lazy_result i =
  e_let "x" (e_num i) (ap lazy_if_positive (times (e_var "x") (e_num 100)))
;;

Printf.printf "Result of lazy_if_positive with x=5: %s\n"
  (match run (lazy_result 5) with
  | Value.VNumLit n -> string_of_int n
  | _ -> "unexpected result")
;;

Printf.printf "Result of lazy_if_positive with x=-1: %s\n"
  (match run (lazy_result (-1)) with
  | Value.VNumLit n -> string_of_int n
  | _ -> "unexpected result")
;;

(* 2. checks whether argument variable is defined in the current environment *)
let is_bound =
  e_rfun "meta"
    (e_let "env"
       (e_prjL (e_prjR (e_var "meta")))
       (e_envlookup "x" (e_var "env")))

let x_bound_example = e_let "x" (e_num 590) (ap is_bound (e_var "x"))
let x_unbound_example = ap is_bound (e_var "x");;

Printf.printf "Result of is_bound with x defined: %s\n"
  (match run x_bound_example with
  | Value.VBoolLit b -> string_of_bool b
  | _ -> "unexpected result")
;;

Printf.printf "Result of is_bound with x undefined: %s\n"
  (match run x_unbound_example with
  | Value.VBoolLit b -> string_of_bool b
  | _ -> "unexpected result")
;;

(* 3. reflective short circuit 
callcc fun k -> 
  let L = left_e in
  let check = rfun meta ->
    let args = prjL meta 
    in
    if L 
      then unquote args 
      else k false
  in
  check e_r
*)

let short_and e_l e_r =
  e_callcc
    (e_fun "k"
       (e_let "L" e_l
          (e_let "check"
             (e_rfun "meta"
                (e_let "args"
                   (e_prjL (e_var "meta"))
                   (e_if (e_var "L")
                      (e_unquote (e_var "args"))
                      (ap (e_var "k") (e_bool false)))))
             (ap (e_var "check") e_r))))
;;

Printf.printf "short_and true  true  = %s\n"
  (match run (short_and (e_bool true) (e_bool true)) with
  | Value.VBoolLit b -> string_of_bool b
  | _ -> "unexpected")
;;

Printf.printf "short_and true  false = %s\n"
  (match run (short_and (e_bool true) (e_bool false)) with
  | Value.VBoolLit b -> string_of_bool b
  | _ -> "unexpected")
;;

Printf.printf "short_and false true  = %s\n"
  (match run (short_and (e_bool false) (e_bool true)) with
  | Value.VBoolLit b -> string_of_bool b
  | _ -> "unexpected")
