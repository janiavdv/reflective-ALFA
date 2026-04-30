#use "types.ml"

module Ctx = struct
  type t = (Identifier.t * Typ.t) list

  let empty : t = []
  let lookup (x : Identifier.t) (ctx : t) : Typ.t option = List.assoc_opt x ctx

  let extend (x : Identifier.t) (ty : Typ.t) (ctx : t) : t =
    (x, ty) :: List.remove_assoc x ctx
end

(* meta type for reflective functions *)
let meta_ty : Typ.t = Prod (Expr, Prod (Env, Cont))
let equal (ty1 : Typ.t) (ty2 : Typ.t) : bool = Typ.equal ty1 ty2

(* Bidirectional type system
ctx |- e => ty    (syn ctx e = Some ty)
ctx |- e <= ty    (ana ctx e ty = true) *)
let rec syn (ctx : Ctx.t) (e : Expr.t) : Typ.t option =
  match e with
  | ENumLit _ -> Some Num
  | EBoolLit _ -> Some Bool
  | ETriv -> Some Unit
  | EVar x -> Ctx.lookup x ctx
  | EUnOp (OpNeg, e) -> if ana ctx e Num then Some Num else None
  | EBinOp (e_l, op, e_r) -> syn_binop ctx e_l op e_r
  | EFun (Simple, _, None, _) -> None
  | EFun (Simple, x, Some ty_in, e_body) -> (
      match syn (Ctx.extend x ty_in ctx) e_body with
      | Some ty_out -> Some (Arrow (ty_in, ty_out))
      | None -> None)
  | EFun (Reflective, x, _, e_body) -> (
      match syn (Ctx.extend x meta_ty ctx) e_body with
      | Some ty_body -> Some (Arrow (meta_ty, ty_body))
      | None -> None)
  | EIf (e_cond, e_then, e_else) -> (
      if not (ana ctx e_cond Bool) then None
      else
        match (syn ctx e_then, syn ctx e_else) with
        | Some ty_then, Some ty_else ->
            if equal ty_then ty_else then Some ty_then else None
        | _ -> None)
  | ELet (x, None, e_def, e_body) -> (
      match syn ctx e_def with
      | Some ty_def -> syn (Ctx.extend x ty_def ctx) e_body
      | None -> None)
  | ELet (x, Some ty_ann, e_def, e_body) ->
      if ana ctx e_def ty_ann then syn (Ctx.extend x ty_ann ctx) e_body
      else None
  | ELetPair (x_l, x_r, e_def, e_body) -> (
      match syn ctx e_def with
      | Some (Prod (ty_l, ty_r)) ->
          let ctx' = Ctx.extend x_l ty_l (Ctx.extend x_r ty_r ctx) in
          syn ctx' e_body
      | _ -> None)
  | EPair (e_l, e_r) -> (
      match (syn ctx e_l, syn ctx e_r) with
      | Some ty_l, Some ty_r -> Some (Prod (ty_l, ty_r))
      | _ -> None)
  | EPrjL e -> (
      match syn ctx e with Some (Prod (ty_l, _)) -> Some ty_l | _ -> None)
  | EPrjR e -> (
      match syn ctx e with Some (Prod (_, ty_r)) -> Some ty_r | _ -> None)
  (* reflection *)
  | EQuote _ -> Some Expr
  | EUnquote e -> ( match syn ctx e with Some Expr -> Some Unit | _ -> None)
  | EEnvGet -> Some Env
  | EEnvLookup (x, e) -> (
      match syn ctx e with Some Env -> Some Bool | _ -> None)
  | ECallCC e -> (
      match syn ctx e with
      | Some (Arrow (Cont, ty_result)) -> Some ty_result
      | _ -> None)
  | ECont e -> ( match syn ctx e with Some Cont -> Some Unit | _ -> None)

and syn_binop (ctx : Ctx.t) (e_l : Expr.t) (op : Expr.binop) (e_r : Expr.t) :
    Typ.t option =
  match op with
  | OpAp -> (
      match syn ctx e_l with
      | Some (Arrow (ty_in, ty_out)) ->
          if ana ctx e_r ty_in then Some ty_out else None
      | _ -> None)
  | OpPlus | OpMinus | OpTimes ->
      if ana ctx e_l Num && ana ctx e_r Num then Some Num else None
  | OpLt | OpGt | OpEq ->
      if ana ctx e_l Num && ana ctx e_r Num then Some Bool else None

and ana (ctx : Ctx.t) (e : Expr.t) (ty : Typ.t) : bool =
  match e with
  | EFun (Simple, x, None, e_body) -> (
      match ty with
      | Arrow (ty_in, ty_out) -> ana (Ctx.extend x ty_in ctx) e_body ty_out
      | _ -> false)
  | EFun (Simple, x, Some ty_in, e_body) -> (
      match ty with
      | Arrow (ty_in', ty_out) ->
          equal ty_in ty_in' && ana (Ctx.extend x ty_in ctx) e_body ty_out
      | _ -> false)
  (* rfun: expected type must be Arrow(meta_ty, ty_body) *)
  | EFun (Reflective, x, _, e_body) -> (
      match ty with
      | Arrow (ty_in, ty_out) ->
          if equal ty_in meta_ty then
            ana (Ctx.extend x meta_ty ctx) e_body ty_out
          else false
      | _ -> false)
  | EPair (e_l, e_r) -> (
      match ty with
      | Prod (ty_l, ty_r) -> ana ctx e_l ty_l && ana ctx e_r ty_r
      | _ -> false)
  | EIf (e_cond, e_then, e_else) ->
      ana ctx e_cond Bool && ana ctx e_then ty && ana ctx e_else ty
  | ELet (x, None, e_def, e_body) -> (
      match syn ctx e_def with
      | Some ty_def -> ana (Ctx.extend x ty_def ctx) e_body ty
      | None -> false)
  | ELet (x, Some ty_ann, e_def, e_body) ->
      ana ctx e_def ty_ann && ana (Ctx.extend x ty_ann ctx) e_body ty
  | ELetPair (x_l, x_r, e_def, e_body) -> (
      match syn ctx e_def with
      | Some (Prod (ty_l, ty_r)) ->
          let ctx' = Ctx.extend x_l ty_l (Ctx.extend x_r ty_r ctx) in
          ana ctx' e_body ty
      | _ -> false)
  (* subsumption *)
  | _ -> ( match syn ctx e with Some ty' -> equal ty ty' | None -> false)
