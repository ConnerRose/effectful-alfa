exception NotImplemented
exception IllTyped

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

  type t =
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
end

module Value = struct
  type t =
    | VNumLit of int
    | VBoolLit of bool
    | VFun of Identifier.t * Typ.t option * Expr.t
    | VPair of t * t
    | VTriv

  let rec to_expr (v : t) : Expr.t =
    match v with
    | VNumLit n -> ENumLit n
    | VBoolLit b -> EBoolLit b
    | VFun (x, ty, body) -> EFun (x, ty, body)
    | VPair (v1, v2) -> EPair (to_expr v1, to_expr v2)
    | VTriv -> ETriv
end

(* TODO: finish implementing subst *)
let rec subst (e1 : Expr.t) (x : Identifier.t) (e2 : Expr.t) : Expr.t =
  let subx = subst e1 x in
  let subx_unless cond = if cond then Fun.id else subx in
  match e2 with
  | EBoolLit _ -> e2
  | ENumLit _ -> e2
  | EVar y -> if Identifier.equal x y then e1 else e2
  | EUnOp (op, e) -> EUnOp (op, subx e)
  | EBinOp (e_l, op, e_r) -> EBinOp (subx e_l, op, subx e_r)
  | EIf (e_cond, e_then, e_else) -> EIf (subx e_cond, subx e_then, subx e_else)
  | EFun (y, ty, e_body) ->
      EFun (y, ty, subx_unless (Identifier.equal x y) e_body)
  | ELet (y, ty, e_def, e_body) ->
      ELet (y, ty, subx e_def, subx_unless (Identifier.equal x y) e_body)
  | ETriv -> e2
  | EPair (e_l, e_r) -> EPair (subx e_l, subx e_r)
  | EPrjL e -> EPrjL (subx e)
  | EPrjR e -> EPrjR (subx e)
  | ELetPair (y_l, y_r, e_def, e_body) ->
      ELetPair
        ( y_l,
          y_r,
          subx e_def,
          subx_unless (Identifier.equal x y_l || Identifier.equal x y_r) e_body
        )

let expecting_num (v : Value.t) : int =
  match v with VNumLit n -> n | _ -> raise IllTyped

let expecting_bool (v : Value.t) : bool =
  match v with VBoolLit b -> b | _ -> raise IllTyped

let expecting_fun (v : Value.t) : Identifier.t * Typ.t option * Expr.t =
  match v with VFun (x, ty, body) -> (x, ty, body) | _ -> raise IllTyped

let expecting_pair_num (v_l : Value.t) (v_r : Value.t) : int * int =
  let n_l = expecting_num v_l in
  let n_r = expecting_num v_r in
  (n_l, n_r)

let expecting_pair_val (v : Value.t) : Value.t * Value.t =
  match v with VPair (v_l, v_r) -> (v_l, v_r) | _ -> raise IllTyped

let eval_unop (op : Expr.unop) (v : Value.t) : Value.t =
  match op with
  | OpNeg ->
      let n = expecting_num v in
      VNumLit (-1 * n)

(* TODO: finish implementing eval *)
let rec eval (e : Expr.t) : Value.t =
  match e with
  | EVar _ -> raise IllTyped
  | ENumLit n -> VNumLit n
  | EBoolLit b -> VBoolLit b
  | EFun (x, ty, e_body) -> VFun (x, ty, e_body)
  | EUnOp (unop, e) -> eval_unop unop (eval e)
  | EBinOp (e_l, binop, e_r) -> eval_binop (eval e_l) binop (eval e_r)
  | EIf (e_cond, e_then, e_else) ->
      let v_cond = expecting_bool (eval e_cond) in
      eval (if v_cond then e_then else e_else)
  | ELet (x, _, e_def, e_body) ->
      eval (subst (Value.to_expr (eval e_def)) x e_body)
  | ETriv -> VTriv
  | EPair (e_l, e_r) -> VPair (eval e_l, eval e_r)
  | EPrjL e ->
      let v_l, v_r = expecting_pair_val (eval e) in
      v_l
  | EPrjR e ->
      let v_l, v_r = expecting_pair_val (eval e) in
      v_r
  | ELetPair (x_l, x_r, e_def, e_body) ->
      let v_l, v_r = expecting_pair_val (eval e_def) in
      eval
        (subst (Value.to_expr v_l) x_l (subst (Value.to_expr v_r) x_r e_body))

and eval_binop (v_l : Value.t) (op : Expr.binop) (v_r : Value.t) : Value.t =
  match op with
  | OpAp ->
      let x, ty, e_body = expecting_fun v_l in
      eval (subst (Value.to_expr v_r) x e_body)
  | OpPlus ->
      let n_l, n_r = expecting_pair_num v_l v_r in
      VNumLit (n_l + n_r)
  | OpMinus ->
      let n_l, n_r = expecting_pair_num v_l v_r in
      VNumLit (n_l - n_r)
  | OpTimes ->
      let n_l, n_r = expecting_pair_num v_l v_r in
      VNumLit (n_l * n_r)
  | OpLt ->
      let n_l, n_r = expecting_pair_num v_l v_r in
      VBoolLit (n_l < n_r)
  | OpGt ->
      let n_l, n_r = expecting_pair_num v_l v_r in
      VBoolLit (n_l > n_r)
  | OpEq ->
      let n_l, n_r = expecting_pair_num v_l v_r in
      VBoolLit (n_l = n_r)
