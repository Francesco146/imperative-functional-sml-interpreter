(* Test di Concorrenza *)

val _ = println_colored (bold ^ bright_cyan) "\n===== ⚡ TEST CONCORRENZA =====\n";

(* 6. Scelta non deterministica *)
(* x := 0; (x := 1) ⊕ (x := 2) *)
val test6 = Seq(
                Assign(Loc "x", Integer 0),
                Choice(
                    Assign(Loc "x", Integer 1), 
                    Assign(Loc "x", Integer 2)
                )
            );
val store6 = [("x", Integer 0)];
val _ = print_colored bright_yellow "\n🔀 Test: Scelta non deterministica\n";
val _ = printreduce(test6, store6);
val _ = comparaSemantiche("Scelta non deterministica", test6, store6);

(* 7. Esecuzione Parallela (Race Condition) *)
(* x := 0; (x := !x + 1) || (x := !x + 2) *)
val test7 = Parallel(
                Assign(Loc "x", Op(Deref(Loc "x"), Plus, Integer 1)),
                Assign(Loc "x", Op(Deref(Loc "x"), Plus, Integer 2))
            );
val store7 = [("x", Integer 0)];
val _ = print_colored bright_yellow "\n🔀 Test: "; 
val _ = TextIO.print("Esecuzione Parallela (Race Condition)\n");
val _ = printreduce(test7, store7);
val _ = comparaSemantiche("Esecuzione Parallela (Race Condition)", test7, store7);

(* 8. Await con condizione *)
(* flag := 0; (flag := 1) || await !flag >= 1 protect x := 42; flag := 0 end; !x *)
val test8 = Seq(
                Parallel(
                    Assign(Loc "flag", Integer 1),
                    Await(Op(Deref(Loc "flag"), GTEQ, Integer 1),
                        Seq(
                            Assign(Loc "x", Integer 42),
                            Assign(Loc "flag", Integer 0)
                        )
                    )
                ),
                Deref(Loc "x")
            );
val store8 = [("flag", Integer 0), ("x", Integer 0)];
val _ = print_colored bright_yellow "\n🔀 Test: "; 
val _ = TextIO.print("Await con condizione\n");
val _ = printreduce(test8, store8);
val _ = comparaSemantiche("Await con condizione", test8, store8);

(* 9. Aggiornamenti simultanei protetti da Mutex *)
(* mutex := 1; count := 0;
   (await mutex >= 1 protect mutex := 0; count := count + 1; mutex := 1 end)
   ||
   (await mutex >= 1 protect mutex := 0; count := count + 2; mutex := 1 end) 
*)
val test9 = 
    let
    val initVars = Seq(Assign(Loc "mutex", Integer 1), Assign(Loc "count", Integer 0))
        val process1 = 
            Seq(
                Await(Op(Deref(Loc "mutex"), GTEQ, Integer 1), 
                    Seq(
                        Assign(Loc "mutex", Integer 0),
                        Seq(
                            Assign(Loc "count", Op(Deref(Loc "count"), Plus, Integer 1)),
                            Assign(Loc "mutex", Integer 1)
                        )
                    )
                ),
                Skip
            )
        val process2 = 
            Seq(
                Await(Op(Deref(Loc "mutex"), GTEQ, Integer 1), 
                    Seq(
                        Assign(Loc "mutex", Integer 0),
                        Seq(
                            Assign(Loc "count", Op(Deref(Loc "count"), Plus, Integer 2)),
                            Assign(Loc "mutex", Integer 1)
                        )
                    )
                ),
                Skip
            )
    in
        Seq(initVars, Parallel(process1, process2))
    end;
val store9 = [("mutex", Integer 0), ("count", Integer 0)];
val _ = print_colored bright_yellow "\n🔀 Test: "; 
val _ = TextIO.print("Aggiornamenti simultanei protetti da Mutex\n");
val _ = printreduce(test9, store9);
val _ = comparaSemantiche("Aggiornamenti simultanei protetti da Mutex", test9, store9);

(* ================================ *)
(* Test alpha-conversion per subst *)
(* Dimostriamo che la sostituzione evita la cattura: sostituiamo (Var "y") in (fn x => fn y => x)
    se non ci fosse alpha-conversion otterremmo una cattura; con alpha-conversion il binder interno viene rinominato. *)
val alpha_test = App(Fn("f", Arrow(int,int), Fn("x", int, Fn("y", int, Var "x"))), Var "z");
(* Ma costruire un vero test che mostri capture richiede una sostituzione manuale: proviamo (fn x => fn y => x) [y := Var "y2"] *)
val capture_prog = AppCBN(Fn("x", int, Fn("y", int, Var "x")), Var "y");
(* Dopo la beta-reduction naive avremmo Fn("y", int, Var "y") che sarebbe catturato; con alpha-conversion il binder interno verrà rinominato. *)
val _ = print_colored bright_yellow "\n🔀 Test: "; 
val _ = TextIO.print("Alpha-conversion (evitare cattura)\n");
val _ = printreduce(capture_prog, []);

(* Esplicito test che mostra differenza CBV vs CBN con effetti collaterali: un argomento che incrementa una locazione *)
(* arg := (x := x + 1; !x) *)
(* La variante CBN duplica l'argomento, causando l'incremento di avvenire più volte se sostituito non valutato. *)
(* Utilizziamo una locazione globale "a" nello store e costruiamo due programmi: uno utilizza CBV (App) e uno utilizza CBN (AppCBN). *)

(* CBV: valuta l'argomento una sola volta, quindi calcola x + x -> incrementa una volta
   CBN: sostituisce l'argomento non valutato in entrambe le occorrenze di x -> incrementa due volte *)

(* 
a := 0; 
(fn x:int => x + x) ( (a := a + 1); !a ) 
*)
val cbv_arg_prog = Seq(
    Assign(Loc "a", Integer 0),
    App(Fn("x", int, Op(Var("x"), Plus, Var("x"))),
    Seq(Assign(Loc "a", Op(Deref(Loc "a"), Plus, Integer 1)), Deref(Loc "a"))
    )
);

(*
a := 0;
( CBN: fn x:int => x + x ) ( (a := a + 1); !a )
*)
val cbn_arg_prog = Seq(
    Assign(Loc "a", Integer 0),
    AppCBN(Fn("x", int, Op(Var("x"), Plus, Var("x"))),
        Seq(
            Assign(Loc "a", Op(Deref(Loc "a"), Plus, Integer 1)), Deref(Loc "a")
        )
    )
);

val _ = print_colored bright_yellow "\n🔀 Test: "; 
val _ = TextIO.print("CBV vs CBN con effetti collaterali\n");
val _ = (printreduce(cbv_arg_prog, [("a", Integer 0)]));
val _ = (printreduce(cbn_arg_prog, [("a", Integer 0)]));
val _ = comparaSemantiche("CBV arg effects", cbv_arg_prog, [("a", Integer 0)]);
val _ = comparaSemanticheCBN("CBN arg effects", cbn_arg_prog, [("a", Integer 0)]);
