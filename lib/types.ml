module Identifier = struct
  type t = string

  let equal = String.equal
end

module Typ = struct
  type t = Num | Bool | Arrow of t * t | Unit | Prod of t * t

  let rec equal ty ty' =
    match (ty, ty') with
    | Unit, Unit | Num, Num | Bool, Bool -> true
    | Arrow (ty_in, ty_out), Arrow (ty_in', ty_out') ->
        equal ty_in ty_in' && equal ty_out ty_out'
    | Prod (ty_l, ty_r), Prod (ty_l', ty_r') ->
        equal ty_l ty_l' && equal ty_r ty_r'
    | _ -> false
end

module Expr = struct
  type unop = OpNeg
  type binop = OpAp | OpLt | OpGt | OpEq | OpPlus | OpMinus | OpTimes

  type op_clause = {
    op_name : string;
    arg_binder : Identifier.t;
    cont_binder : Identifier.t;
    body : t;
  }

  and handler = {
    ret_binder : Identifier.t;
    ret_body : t;
    op_clauses : op_clause list;
  }

  and t =
    | EVar of Identifier.t
    | ENumLit of int
    | EBoolLit of bool
    | EUnOp of unop * t
    | EBinOp of t * binop * t
    | EIf of t * t * t
    | EFun of Identifier.t * Typ.t option * t
    | ELet of Identifier.t * Typ.t option * t * t
    | EPair of t * t
    | ETriv
    | ELetPair of Identifier.t * Identifier.t * t * t
    | EPrjL of t
    | EPrjR of t
    | ERet of t
    | EOp of string * t * Identifier.t * t
    | EHandler of handler
    | EHandle of t * t
end

module Value = struct
  type t =
    | VNumLit of int
    | VBoolLit of bool
    | VFun of Identifier.t * Typ.t option * Expr.t
    | VPair of t * t
    | VTriv
    | VHandler of Expr.handler

  let rec to_expr (v : t) : Expr.t =
    match v with
    | VNumLit n -> ENumLit n
    | VBoolLit b -> EBoolLit b
    | VFun (x, ty, body) -> EFun (x, ty, body)
    | VPair (v1, v2) -> EPair (to_expr v1, to_expr v2)
    | VTriv -> ETriv
    | VHandler h -> EHandler h

  let rec to_string (v : t) : string =
    match v with
    | VNumLit n -> string_of_int n
    | VBoolLit b -> string_of_bool b
    | VFun _ -> "<fun>"
    | VPair (v1, v2) -> "(" ^ to_string v1 ^ ", " ^ to_string v2 ^ ")"
    | VTriv -> "()"
    | VHandler _ -> "<handler>"
end

module Result = struct
  type t = RVal of Value.t | ROp of string * Value.t * Identifier.t * Expr.t

  let to_string (r : t) : string =
    match r with
    | RVal v -> Value.to_string v
    | ROp (op, v, x, _) -> op ^ "(" ^ Value.to_string v ^ ", " ^ x ^ ". <cont>)"
end
