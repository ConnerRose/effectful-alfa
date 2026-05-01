open Effectful_alfa.Types

(* Nondeterminism handler: interprets choose by exploring both branches.
   Since ALFA lacks lists, we collect results into pairs.
   handler type: τ ! {choose} => (τ × τ) ! ∅
     ret x         -> (x, x)                         (leaf: duplicate the result)
     choose(_, k)  -> (prjL(k(true)), prjL(k(false))) (branch: take left of each) *)
let choose_handler : Expr.handler =
  {
    ret_binder = "x";
    ret_body = ERet (EPair (EVar "x", EVar "x"));
    op_clauses =
      [
        {
          op_name = "choose";
          arg_binder = "_";
          cont_binder = "k";
          body =
            (* (prjL(k(true)), prjL(k(false))) *)
            ERet
              (EPair
                 ( EPrjL (EBinOp (EVar "k", OpAp, EBoolLit true)),
                   EPrjL (EBinOp (EVar "k", OpAp, EBoolLit false)) ));
        };
      ];
  }

(* Example 1: Single choice between 1 and 2.
   with choose_handler handle
     choose((), b. if b then ret 1 else ret 2)
   Expected: (1, 2) *)
let example1 =
  Expr.EHandle
    ( EHandler choose_handler,
      EOp
        ( "choose",
          ETriv,
          "b",
          EIf (EVar "b", ERet (ENumLit 1), ERet (ENumLit 2)) ) )

(* Example 2: Choose then add.
   with choose_handler handle
     choose((), b. if b then ret 10 else ret 20)
   Expected: (10, 20) *)
let example2 =
  Expr.EHandle
    ( EHandler choose_handler,
      EOp
        ( "choose",
          ETriv,
          "b",
          EIf (EVar "b", ERet (ENumLit 10), ERet (ENumLit 20)) ) )

(* Example 3: Choose a number, then double it.
   with choose_handler handle
     choose((), b.
       let x = (if b then 3 else 7) in
       ret (x + x))
   Expected: (6, 14) *)
let example3 =
  Expr.EHandle
    ( EHandler choose_handler,
      EOp
        ( "choose",
          ETriv,
          "b",
          ELet
            ( "x",
              None,
              EIf (EVar "b", ENumLit 3, ENumLit 7),
              ERet (EBinOp (EVar "x", OpPlus, EVar "x")) ) ) )

let () =
  let examples =
    [
      ("choose 1 or 2", example1);
      ("choose 10 or 20", example2);
      ("choose and double", example3);
    ]
  in
  Printf.printf "=== Nondeterminism ===\n";
  List.iter
    (fun (name, e) ->
      Printf.printf "  %-30s => %s\n" name (Effectful_alfa.Eval.run e))
    examples
