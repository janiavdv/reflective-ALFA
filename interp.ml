#use "types.ml"

let expecting_num (v : Value.t) : int =
  match v with VNumLit n -> n | _ -> raise IllTyped

let expecting_bool (v : Value.t) : bool =
  match v with VBoolLit b -> b | _ -> raise IllTyped

let expecting_closure (v : Value.t) :
    EvalKind.t * Identifier.t * Typ.t option * Expr.t * Env.t =
  match v with
  | VClosure (k, x, ty, body, env) -> (k, x, ty, body, env)
  | _ -> raise IllTyped

let expecting_cont (v : Value.t) : Cont.t =
  match v with VCont cont -> cont | _ -> raise IllTyped

let eval_unop (op : Expr.unop) (v : Value.t) : Value.t =
  match op with
  | OpNeg ->
      let n = expecting_num v in
      VNumLit (-1 * n)

let rec eval (e : Expr.t) (env : Env.t) (cont : Cont.t) : Value.t =
  match e with
  | EVar x -> (
      match Env.lookup x env with Some v -> cont v | None -> raise IllTyped)
  | ENumLit n -> cont (VNumLit n)
  | EBoolLit b -> cont (VBoolLit b)
  | ETriv -> cont VTriv
  | EFun (k, x, ty, e_body) -> cont (VClosure (k, x, ty, e_body, env))
  | EUnOp (unop, e) -> eval e env (fun v -> cont (eval_unop unop v))
  | EBinOp (e_l, binop, e_r) -> eval_binop e_l binop e_r env cont
  | EIf (e_cond, e_then, e_else) ->
      eval e_cond env (fun v_cond ->
          if expecting_bool v_cond then eval e_then env cont
          else eval e_else env cont)
  | EPair (e_l, e_r) ->
      eval e_l env (fun v_l ->
          eval e_r env (fun v_r -> cont (VPair (v_l, v_r))))
  | EPrjL e ->
      eval e env (fun v ->
          match v with VPair (l, _) -> cont l | _ -> raise IllTyped)
  | EPrjR e ->
      eval e env (fun v ->
          match v with VPair (_, r) -> cont r | _ -> raise IllTyped)
  | ELet (x, _, e_def, e_body) ->
      eval e_def env (fun v_def -> eval e_body (Env.extend x v_def env) cont)
  | ELetPair (x_l, x_r, e_def, e_body) ->
      eval e_def env (fun v_def ->
          match v_def with
          | VPair (l, r) ->
              eval e_body (Env.extend x_l l (Env.extend x_r r env)) cont
          | _ -> raise IllTyped)
  | EQuote e ->
      cont (VExpr e)
      (* quote just returns the unevaluated expression as a value *)
  | EUnquote e ->
      eval e env (fun v ->
          match v with
          | VExpr e' ->
              eval e' env
                cont (* unquote evaluates the expression inside the VExpr *)
          | _ -> raise IllTyped)
  | EEnvGet -> cont (VEnv env)
  | EEnvLookup (x, e_env) ->
      eval e_env env (fun v_env ->
          match v_env with
          | VEnv env' -> (
              match Env.lookup x env' with
              | Some _ -> cont (VBoolLit true)
              | None -> cont (VBoolLit false))
          | _ -> raise IllTyped)
  | ECont e -> eval e env (fun v -> expecting_cont v VTriv)
  | ECallCC e ->
      eval e env (fun f ->
          match f with
          | VClosure (Simple, x, _, body, clos_env) ->
              eval body (Env.extend x (VCont cont) clos_env) cont
          | _ -> raise IllTyped)

and eval_binop (e_l : Expr.t) (op : Expr.binop) (e_r : Expr.t) (env : Env.t)
    (cont : Value.t -> Value.t) : Value.t =
  match op with
  | OpAp ->
      eval e_l env (fun v_fun ->
          match v_fun with
          | VClosure (Simple, x, _, e_body, closure_env) ->
              eval e_r env (fun v_arg ->
                  eval e_body (Env.extend x v_arg closure_env) cont)
          | VClosure (Reflective, x, _, e_body, closure_env) ->
              let meta_args : Value.t = VExpr e_r in
              let meta_env : Value.t = VEnv env in
              let meta_cont : Value.t = VCont cont in
              let meta_tup : Value.t =
                VPair (meta_args, VPair (meta_env, meta_cont))
              in
              eval e_body (Env.extend x meta_tup closure_env) Cont.identity
          (* apply continuation *)
          | VCont c -> eval e_r env (fun v_arg -> c v_arg)
          | _ -> raise IllTyped)
  | OpPlus ->
      eval e_l env (fun v_l ->
          eval e_r env (fun v_r ->
              cont (VNumLit (expecting_num v_l + expecting_num v_r))))
  | OpMinus ->
      eval e_l env (fun v_l ->
          eval e_r env (fun v_r ->
              cont (VNumLit (expecting_num v_l - expecting_num v_r))))
  | OpTimes ->
      eval e_l env (fun v_l ->
          eval e_r env (fun v_r ->
              cont (VNumLit (expecting_num v_l * expecting_num v_r))))
  | OpLt ->
      eval e_l env (fun v_l ->
          eval e_r env (fun v_r ->
              cont (VBoolLit (expecting_num v_l < expecting_num v_r))))
  | OpGt ->
      eval e_l env (fun v_l ->
          eval e_r env (fun v_r ->
              cont (VBoolLit (expecting_num v_l > expecting_num v_r))))
  | OpEq ->
      eval e_l env (fun v_l ->
          eval e_r env (fun v_r ->
              cont (VBoolLit (expecting_num v_l = expecting_num v_r))))
