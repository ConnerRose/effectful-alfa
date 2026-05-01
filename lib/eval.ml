open Types

exception IllTyped

let gensym_counter = ref 0

let gensym () =
  let n = !gensym_counter in
  gensym_counter := n + 1;
  "__k_arg_" ^ string_of_int n

let rec subst (e1 : Expr.t) (x : Identifier.t) (e2 : Expr.t) : Expr.t =
  let subx = subst e1 x in
  let subx_unless cond = if cond then Fun.id else subx in
  match e2 with
  | EBoolLit _ -> e2
  | ENumLit _ -> e2
  | ETriv -> e2
  | EVar y -> if Identifier.equal x y then e1 else e2
  | EUnOp (op, e) -> EUnOp (op, subx e)
  | EBinOp (e_l, op, e_r) -> EBinOp (subx e_l, op, subx e_r)
  | EIf (e_cond, e_then, e_else) -> EIf (subx e_cond, subx e_then, subx e_else)
  | EFun (y, ty, e_body) ->
      EFun (y, ty, subx_unless (Identifier.equal x y) e_body)
  | ELet (y, ty, e_def, e_body) ->
      ELet (y, ty, subx e_def, subx_unless (Identifier.equal x y) e_body)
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
  (* Effects *)
  | ERet e -> ERet (subx e)
  | EOp (op_name, e_arg, y, e_cont) ->
      EOp (op_name, subx e_arg, y, subx_unless (Identifier.equal x y) e_cont)
  | EHandler h -> EHandler (subst_handler e1 x h)
  | EHandle (e_h, e_body) -> EHandle (subx e_h, subx e_body)

and subst_handler (e1 : Expr.t) (x : Identifier.t) (h : Expr.handler) :
    Expr.handler =
  let ret_body =
    if Identifier.equal x h.ret_binder then h.ret_body
    else subst e1 x h.ret_body
  in
  let op_clauses =
    List.map
      (fun (cl : Expr.op_clause) ->
        if Identifier.equal x cl.arg_binder || Identifier.equal x cl.cont_binder
        then cl
        else { cl with body = subst e1 x cl.body })
      h.op_clauses
  in
  { ret_binder = h.ret_binder; ret_body; op_clauses }

let expecting_val (r : Result.t) : Value.t =
  match r with
  | RVal v -> v
  | ROp _ -> failwith "expected a value, got an unhandled operation"

let expecting_num (v : Value.t) : int =
  match v with VNumLit n -> n | _ -> raise IllTyped

let expecting_bool (v : Value.t) : bool =
  match v with VBoolLit b -> b | _ -> raise IllTyped

let expecting_fun (v : Value.t) : Identifier.t * Typ.t option * Expr.t =
  match v with VFun (x, ty, body) -> (x, ty, body) | _ -> raise IllTyped

let expecting_handler (v : Value.t) : Expr.handler =
  match v with VHandler h -> h | _ -> raise IllTyped

let expecting_pair_num (v_l : Value.t) (v_r : Value.t) : int * int =
  (expecting_num v_l, expecting_num v_r)

let expecting_pair_val (v : Value.t) : Value.t * Value.t =
  match v with VPair (v_l, v_r) -> (v_l, v_r) | _ -> raise IllTyped

let eval_unop (op : Expr.unop) (v : Value.t) : Value.t =
  match op with OpNeg -> VNumLit (-1 * expecting_num v)

(* Eval-Handle-Op: find a matching clause and build the deep-handling
   continuation, then evaluate the clause body. *)
let eval_handle_op (h : Expr.handler) (op_name : string) (v_arg : Value.t)
    (cont_binder : Identifier.t) (cont_body : Expr.t)
    (eval_fn : Expr.t -> Result.t) : Result.t =
  let clause =
    List.find_opt
      (fun (cl : Expr.op_clause) -> String.equal cl.op_name op_name)
      h.op_clauses
  in
  match clause with
  | Some cl ->
      (* Build the continuation function: fun z -> with h handle [z/cont_binder] cont_body *)
      let z = gensym () in
      let k_body =
        Expr.EHandle (EHandler h, subst (EVar z) cont_binder cont_body)
      in
      let k_fun = Expr.EFun (z, None, k_body) in
      (* [v_arg / x_i, k_fun / k_i] e_i *)
      let body =
        subst (Value.to_expr v_arg) cl.arg_binder
          (subst k_fun cl.cont_binder cl.body)
      in
      eval_fn body
  | None ->
      (* Eval-Handle-Fwd: forward unhandled operation, re-wrapping continuation *)
      let new_cont = Expr.EHandle (EHandler h, cont_body) in
      ROp (op_name, v_arg, cont_binder, new_cont)

let rec eval (e : Expr.t) : Result.t =
  match e with
  | EVar _ -> raise IllTyped
  | ENumLit n -> RVal (VNumLit n)
  | EBoolLit b -> RVal (VBoolLit b)
  | ETriv -> RVal VTriv
  | EFun (x, ty, e_body) -> RVal (VFun (x, ty, e_body))
  | EUnOp (unop, e) -> RVal (eval_unop unop (expecting_val (eval e)))
  | EBinOp (e_l, binop, e_r) ->
      eval_binop (expecting_val (eval e_l)) binop (expecting_val (eval e_r))
  | EIf (e_cond, e_then, e_else) ->
      let v_cond = expecting_bool (expecting_val (eval e_cond)) in
      eval (if v_cond then e_then else e_else)
  | ELet (x, _, e_def, e_body) ->
      let v_def = expecting_val (eval e_def) in
      eval (subst (Value.to_expr v_def) x e_body)
  | EPair (e_l, e_r) ->
      let v_l = expecting_val (eval e_l) in
      let v_r = expecting_val (eval e_r) in
      RVal (VPair (v_l, v_r))
  | EPrjL e ->
      let v_l, _ = expecting_pair_val (expecting_val (eval e)) in
      RVal v_l
  | EPrjR e ->
      let _, v_r = expecting_pair_val (expecting_val (eval e)) in
      RVal v_r
  | ELetPair (x_l, x_r, e_def, e_body) ->
      let v_l, v_r = expecting_pair_val (expecting_val (eval e_def)) in
      eval
        (subst (Value.to_expr v_l) x_l (subst (Value.to_expr v_r) x_r e_body))
  (* Algebraic effects *)
  | ERet e ->
      let v = expecting_val (eval e) in
      RVal v
  | EOp (op_name, e_arg, x, e_cont) ->
      (* Eval-Op: evaluate the argument, then suspend *)
      let v_arg = expecting_val (eval e_arg) in
      ROp (op_name, v_arg, x, e_cont)
  | EHandler h -> RVal (VHandler h)
  | EHandle (e_h, e_body) -> (
      let h = expecting_handler (expecting_val (eval e_h)) in
      let r = eval e_body in
      match r with
      | RVal v ->
          (* Eval-Handle-Ret: invoke return clause *)
          eval (subst (Value.to_expr v) h.ret_binder h.ret_body)
      | ROp (op_name, v_arg, cont_binder, cont_body) ->
          eval_handle_op h op_name v_arg cont_binder cont_body eval)

and eval_binop (v_l : Value.t) (op : Expr.binop) (v_r : Value.t) : Result.t =
  match op with
  | OpAp ->
      let x, _, e_body = expecting_fun v_l in
      eval (subst (Value.to_expr v_r) x e_body)
  | OpPlus ->
      let n_l, n_r = expecting_pair_num v_l v_r in
      RVal (VNumLit (n_l + n_r))
  | OpMinus ->
      let n_l, n_r = expecting_pair_num v_l v_r in
      RVal (VNumLit (n_l - n_r))
  | OpTimes ->
      let n_l, n_r = expecting_pair_num v_l v_r in
      RVal (VNumLit (n_l * n_r))
  | OpLt ->
      let n_l, n_r = expecting_pair_num v_l v_r in
      RVal (VBoolLit (n_l < n_r))
  | OpGt ->
      let n_l, n_r = expecting_pair_num v_l v_r in
      RVal (VBoolLit (n_l > n_r))
  | OpEq ->
      let n_l, n_r = expecting_pair_num v_l v_r in
      RVal (VBoolLit (n_l = n_r))

let run (e : Expr.t) : string = Result.to_string (eval e)
