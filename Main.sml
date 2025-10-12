(* Termina anche in caso di errori *)
val _ = (
    use "Interactive.sml"
    handle Fail msg =>
        (print ("Uncaught Fail: " ^ msg ^ "\n"); quit ())
    | e =>
        (print ("Uncaught exception: " ^ exnName e ^ "\n"); quit ())
);

(* Termina l'interprete *)
quit();
