(* Test di Concorrenza *)

val _ = println_colored (bold ^ bright_cyan) "\n===== ⚡ TEST CONCORRENZA =====\n";

(* 6. Scelta non deterministica *)
(* x := 0; (x := 1) ⊕ (x := 2) *)
val test6 = Syntax.Seq(
                Syntax.Assign("x", Syntax.Integer 0),
                Syntax.Choice(
                    Syntax.Assign("x", Syntax.Integer 1), 
                    Syntax.Assign("x", Syntax.Integer 2)
                )
            );
val store6 = [("x", 0)];
val _ = print_colored bright_yellow "\n🔀 Test: Scelta non deterministica\n";
val _ = printreduce(test6, store6);
val _ = comparaSemantiche("Scelta non deterministica", test6, store6);

(* 7. Esecuzione Parallela (Race Condition) *)
(* x := 0; (x := !x + 1) || (x := !x + 2) *)
val test7 = Syntax.Parallel(
                Syntax.Assign("x", Syntax.Op(Syntax.Deref("x"), Syntax.Plus, Syntax.Integer 1)),
                Syntax.Assign("x", Syntax.Op(Syntax.Deref("x"), Syntax.Plus, Syntax.Integer 2))
            );
val store7 = [("x", 0)];
val _ = print_colored bright_yellow "\n🔀 Test: "; 
val _ = TextIO.print("Esecuzione Parallela (Race Condition)\n");
val _ = printreduce(test7, store7);
val _ = comparaSemantiche("Esecuzione Parallela (Race Condition)", test7, store7);

(* 8. Await con condizione *)
(* flag := 0; (flag := 1) || await !flag >= 1 protect x := 42; flag := 0 end; !x *)
val test8 = Syntax.Seq(
                Syntax.Parallel(
                    Syntax.Assign("flag", Syntax.Integer 1),
                    Syntax.Await(Syntax.Op(Syntax.Deref("flag"), Syntax.GTEQ, Syntax.Integer 1),
                        Syntax.Seq(
                            Syntax.Assign("x", Syntax.Integer 42),
                            Syntax.Assign("flag", Syntax.Integer 0)
                        )
                    )
                ),
                Syntax.Deref("x")
            );
val store8 = [("flag", 0), ("x", 0)];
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
        val initVars = Syntax.Seq(Syntax.Assign("mutex", Syntax.Integer 1), Syntax.Assign("count", Syntax.Integer 0))
        val process1 = 
            Syntax.Seq(
                Syntax.Await(Syntax.Op(Syntax.Deref("mutex"), Syntax.GTEQ, Syntax.Integer 1), 
                    Syntax.Seq(
                        Syntax.Assign("mutex", Syntax.Integer 0),
                        Syntax.Seq(
                            Syntax.Assign("count", Syntax.Op(Syntax.Deref("count"), Syntax.Plus, Syntax.Integer 1)),
                            Syntax.Assign("mutex", Syntax.Integer 1)
                        )
                    )
                ),
                Syntax.Skip
            )
        val process2 = 
            Syntax.Seq(
                Syntax.Await(Syntax.Op(Syntax.Deref("mutex"), Syntax.GTEQ, Syntax.Integer 1), 
                    Syntax.Seq(
                        Syntax.Assign("mutex", Syntax.Integer 0),
                        Syntax.Seq(
                            Syntax.Assign("count", Syntax.Op(Syntax.Deref("count"), Syntax.Plus, Syntax.Integer 2)),
                            Syntax.Assign("mutex", Syntax.Integer 1)
                        )
                    )
                ),
                Syntax.Skip
            )
    in
        Syntax.Seq(initVars, Syntax.Parallel(process1, process2))
    end;
val store9 = [("mutex", 0), ("count", 0)];
val _ = print_colored bright_yellow "\n🔀 Test: "; 
val _ = TextIO.print("Aggiornamenti simultanei protetti da Mutex\n");
val _ = printreduce(test9, store9);
val _ = comparaSemantiche("Aggiornamenti simultanei protetti da Mutex", test9, store9);

(* ================================ *)
(* Test alpha-conversion per subst *)
(* Dimostriamo che la sostituzione evita la cattura: sostituiamo (Var "y") in (fn x => fn y => x)
    se non ci fosse alpha-conversion otterremmo una cattura; con alpha-conversion il binder interno viene rinominato. *)
val alpha_test = Syntax.App(Syntax.Fn("f", Arrow(int,int), Syntax.Fn("x", int, Syntax.Fn("y", int, Syntax.Var "x"))), Syntax.Var "z");
(* Ma costruire un vero test che mostri capture richiede una sostituzione manuale: proviamo (fn x => fn y => x) [y := Var "y2"] *)
val capture_prog = Syntax.AppCBN(Syntax.Fn("x", int, Syntax.Fn("y", int, Syntax.Var "x")), Syntax.Var "y");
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
val cbv_arg_prog = Syntax.Seq(
    Syntax.Assign("a", Syntax.Integer 0),
    Syntax.App(Syntax.Fn("x", int, Syntax.Op(Syntax.Var("x"), Syntax.Plus, Syntax.Var("x"))),
        Syntax.Seq(Syntax.Assign("a", Syntax.Op(Syntax.Deref("a"), Syntax.Plus, Syntax.Integer 1)), Syntax.Deref("a"))
    )
);

(*
a := 0;
( CBN: fn x:int => x + x ) ( (a := a + 1); !a )
*)
val cbn_arg_prog = Syntax.Seq(
    Syntax.Assign("a", Syntax.Integer 0),
    Syntax.AppCBN(Syntax.Fn("x", int, Syntax.Op(Syntax.Var("x"), Syntax.Plus, Syntax.Var("x"))),
        Syntax.Seq(
            Syntax.Assign("a", Syntax.Op(Syntax.Deref("a"), Syntax.Plus, Syntax.Integer 1)), Syntax.Deref("a")
        )
    )
);

val _ = print_colored bright_yellow "\n🔀 Test: "; 
val _ = TextIO.print("CBV vs CBN con effetti collaterali\n");
val _ = (printreduce(cbv_arg_prog, [("a",0)]));
val _ = (printreduce(cbn_arg_prog, [("a",0)]));
val _ = comparaSemantiche("CBV arg effects", cbv_arg_prog, [("a",0)]);
val _ = comparaSemanticheCBN("CBN arg effects", cbn_arg_prog, [("a",0)]);
