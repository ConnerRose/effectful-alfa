open Effectful_alfa.Types

(* State handler: interprets get/set by threading state through continuations.
   handler type: τ ! {get, set} => (Num -> τ) ! ∅
     ret x          -> fun s -> x         (return value, ignore final state)
     get(_, k)      -> fun s -> k(s)(s)   (resume with current state, pass it along)
     set(v, k)      -> fun s -> k(())(v)  (resume with unit, new state is v) *)
let state_handler : Expr.handler =
  {
    ret_binder = "x";
    ret_body = (* fun s -> x *)
               EFun ("s", None, EVar "x");
    op_clauses =
      [
        {
          op_name = "get";
          arg_binder = "_";
          cont_binder = "k";
          body =
            (* fun s -> k(s)(s) *)
            EFun
              ( "s",
                None,
                EBinOp (EBinOp (EVar "k", OpAp, EVar "s"), OpAp, EVar "s") );
        };
        {
          op_name = "set";
          arg_binder = "v";
          cont_binder = "k";
          body =
            (* fun s -> k(())(v) *)
            EFun
              ( "s",
                None,
                EBinOp (EBinOp (EVar "k", OpAp, ETriv), OpAp, EVar "v") );
        };
      ];
  }

(* Helper: run a stateful computation with initial state n.
   (with state_handler handle body)(n) *)
let run_state (body : Expr.t) (init : int) : Expr.t =
  EBinOp (EHandle (EHandler state_handler, body), OpAp, ENumLit init)

(* Example 1: Get the initial state.
   (with state_handler handle get((), x. ret x))(5)
   Expected: 5 *)
let example1 = run_state (EOp ("get", ETriv, "x", ERet (EVar "x"))) 5

(* Example 2: Set the state, then get it.
   (with state_handler handle set(42, _. get((), x. ret x)))(0)
   Expected: 42 *)
let example2 =
  run_state
    (EOp ("set", ENumLit 42, "_", EOp ("get", ETriv, "x", ERet (EVar "x"))))
    0

(* Example 3: Get the state, increment it, set, then get again.
   (with state_handler handle
     get((), x.
       set(x + 1, _.
         get((), y. ret y))))(10)
   Expected: 11 *)
let example3 =
  run_state
    (EOp
       ( "get",
         ETriv,
         "x",
         EOp
           ( "set",
             EBinOp (EVar "x", OpPlus, ENumLit 1),
             "_",
             EOp ("get", ETriv, "y", ERet (EVar "y")) ) ))
    10

(* Example 4: Multiple state updates.
   (with state_handler handle
     set(1, _.
       get((), a.
         set(a + a, _.
           get((), b. ret b)))))(0)
   Expected: 2 *)
let example4 =
  run_state
    (EOp
       ( "set",
         ENumLit 1,
         "_",
         EOp
           ( "get",
             ETriv,
             "a",
             EOp
               ( "set",
                 EBinOp (EVar "a", OpPlus, EVar "a"),
                 "_",
                 EOp ("get", ETriv, "b", ERet (EVar "b")) ) ) ))
    0

let () =
  let examples =
    [
      ("get initial state", example1);
      ("set then get", example2);
      ("get, increment, get", example3);
      ("multiple updates", example4);
    ]
  in
  Printf.printf "=== State ===\n";
  List.iter
    (fun (name, e) ->
      Printf.printf "  %-30s => %s\n" name (Effectful_alfa.Eval.run e))
    examples
