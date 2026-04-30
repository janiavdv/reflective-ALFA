exception NotImplemented
exception IllTyped

module Identifier = struct
  type t = string

  let equal = String.equal
end

module Typ = struct
  type t =
    | Num
    | Bool
    | Arrow of t * t
    | Unit
    | Prod of t * t
    | Expr (* type of quoted expr -> VExpr *)
    | Env (* type of env -> VEnv*)
    | Cont (* type of cont -> VCont *)

  let rec equal ty ty' =
    match (ty, ty') with
    | Unit, Unit | Num, Num | Bool, Bool | Expr, Expr | Env, Env | Cont, Cont ->
        true
    | Arrow (ty_in, ty_out), Arrow (ty_in', ty_out') ->
        equal ty_in ty_in' && equal ty_out ty_out'
    | Prod (ty_l, ty_r), Prod (ty_l', ty_r') ->
        equal ty_l ty_l' && equal ty_r ty_r'
    | _ -> false
end

module EvalKind = struct
  type t = Simple | Reflective
end

module Expr = struct
  type unop = OpNeg
  type binop = OpAp | OpLt | OpGt | OpEq | OpPlus | OpMinus | OpTimes

  type t =
    | EVar of Identifier.t
    | ENumLit of int
    | EBoolLit of bool
    | EUnOp of unop * t
    | EBinOp of t * binop * t
    | EIf of t * t * t
    (* efun takes eval kind 
     - simple: call by value
     - reflective: gets unevaluated args, env, and cont *)
    | EFun of EvalKind.t * Identifier.t * Typ.t option * t
    | ELet of Identifier.t * Typ.t option * t * t
    | EPair of t * t
    | ETriv
    | ELetPair of Identifier.t * Identifier.t * t * t
    | EPrjL of t
    | EPrjR of t
    | EQuote of t (* suspends evaluation *)
    | EUnquote of t (* forces evaluation *)
    | EEnvGet (* gets the current environment *)
    | EEnvLookup of Identifier.t * t
    | ECont of t (* apply a continuation to an expr *)
    | ECallCC of t (* call with current continuation *)
end

module rec Cont : sig
  type t = Value.t -> Value.t

  val identity : t
end = struct
  type t = Value.t -> Value.t

  let identity v = v
end

and Value : sig
  type t =
    | VNumLit of int
    | VBoolLit of bool
    | VClosure of EvalKind.t * Identifier.t * Typ.t option * Expr.t * Env.t
    | VPair of t * t
    | VTriv
    | VExpr of Expr.t
    | VEnv of Env.t
    | VCont of Cont.t

  val to_expr : t -> Expr.t
end = struct
  type t =
    | VNumLit of int
    | VBoolLit of bool
    | VClosure of EvalKind.t * Identifier.t * Typ.t option * Expr.t * Env.t
    | VPair of t * t
    | VTriv
    | VExpr of Expr.t (* unevaluated expressions *)
    | VEnv of Env.t
    | VCont of Cont.t

  let rec to_expr (v : t) : Expr.t =
    match v with
    | VNumLit n -> ENumLit n
    | VBoolLit b -> EBoolLit b
    | VClosure (k, x, ty, body, _) -> EFun (k, x, ty, body)
    | VPair (v1, v2) -> EPair (to_expr v1, to_expr v2)
    | VTriv -> ETriv
    | VExpr e -> EQuote e
    | VEnv _ -> ETriv
    | VCont _ -> ETriv
end

and Env : sig
  type t

  val empty : t
  val lookup : Identifier.t -> t -> Value.t option
  val extend : Identifier.t -> Value.t -> t -> t
  val to_list : t -> (Identifier.t * Value.t) list
end = struct
  type t = (Identifier.t * Value.t) list

  let empty = []
  let lookup x env = List.assoc_opt x env
  let extend x v env = (x, v) :: List.remove_assoc x env
  let to_list env = env
end
