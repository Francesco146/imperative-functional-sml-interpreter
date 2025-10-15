(* Termina anche in caso di errori *)
val _ = (
    use "Interactive.sml"
    handle Fail msg =>
        (print ("\nFail non catturato: " ^ msg ^ "\n"); quit ())
    | e =>
        (print ("\nEccezione non catturata: " ^ exnName e ^ "\n"); quit ())
);

(* Termina l'interprete *)
quit();
