(* Termina anche in caso di errori *)
val _ = (
    use "Interactive.sml"
    handle Fail msg =>
        (print ("Fail non catturato: " ^ msg ^ "\n"); quit ())
    | e =>
        (print ("Eccezione non catturata: " ^ exnName e ^ "\n"); quit ())
);

(* Termina l'interprete *)
quit();
