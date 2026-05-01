open Effectful_alfa.Types

(* Exception handler: catches "raise" and discards the continuation.
   handler type: τ ! {raise} => τ ! ∅
     ret x     -> ret x          (pass through values)
     raise(v, k) -> ret v        (return the raised value, discard k) *)
let exn_handler : Expr.handler =
  {
    ret_binder = "x";
    ret_body = ERet (EVar "x");
    op_clauses =
      [
        {
          op_name = "raise";
          arg_binder = "v";
          cont_binder = "_k";
          body = ERet (EVar "v");
        };
      ];
  }

(* Example 1: A pure computation under the exception handler.
   with exn_handler handle (ret 42)
   Expected: 42 *)
let example1 = Expr.EHandle (EHandler exn_handler, ERet (ENumLit 42))

(* Example 2: Raise an exception immediately.
   with exn_handler handle raise(99, x. ret x)
   Expected: 99 (the continuation is discarded) *)
let example2 =
  Expr.EHandle
    (EHandler exn_handler, EOp ("raise", ENumLit 99, "x", ERet (EVar "x")))

(* Example 3: Computation that does work, then raises.
   with exn_handler handle
     let y = 1 + 2 in
     raise(y, x. ret (x + 100))
   Expected: 3 (raise returns 3, continuation x. ret(x+100) is discarded) *)
let example3 =
  Expr.EHandle
    ( EHandler exn_handler,
      ELet
        ( "y",
          None,
          EBinOp (ENumLit 1, OpPlus, ENumLit 2),
          EOp
            ( "raise",
              EVar "y",
              "x",
              ERet (EBinOp (EVar "x", OpPlus, ENumLit 100)) ) ) )

(* Example 4: Nested handlers — inner handler catches, outer never fires.
   with exn_handler handle
     with exn_handler handle
       raise(7, x. ret x)
   Expected: 7 *)
let example4 =
  Expr.EHandle
    ( EHandler exn_handler,
      EHandle
        (EHandler exn_handler, EOp ("raise", ENumLit 7, "x", ERet (EVar "x")))
    )

let () =
  let examples =
    [
      ("pure value under handler", example1);
      ("raise immediately", example2);
      ("compute then raise", example3);
      ("nested handlers", example4);
    ]
  in
  Printf.printf "=== Exceptions ===\n";
  List.iter
    (fun (name, e) ->
      Printf.printf "  %-30s => %s\n" name (Effectful_alfa.Eval.run e))
    examples
