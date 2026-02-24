val _ = println_colored (bold ^ bright_cyan) "\n===== ⚡ TEST CONCORRENZA =====\n";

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

val test7 = Parallel(
                Assign(Loc "x", Op(Deref(Loc "x"), Plus, Integer 1)),
                Assign(Loc "x", Op(Deref(Loc "x"), Plus, Integer 2))
            );
val store7 = [("x", Integer 0)];
val _ = print_colored bright_yellow "\n🔀 Test: "; 
val _ = TextIO.print("Esecuzione Parallela (Race Condition)\n");
val _ = printreduce(test7, store7);
val _ = comparaSemantiche("Esecuzione Parallela (Race Condition)", test7, store7);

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

val alpha_test = App(Fn("f", Arrow(int,int), Fn("x", int, Fn("y", int, Var "x"))), Var "z");

val capture_prog = AppCBN(Fn("x", int, Fn("y", int, Var "x")), Var "y");

val _ = print_colored bright_yellow "\n🔀 Test: "; 
val _ = TextIO.print("Alpha-conversion (evitare cattura)\n");
val _ = printreduce(capture_prog, []);

val cbv_arg_prog = Seq(
    Assign(Loc "a", Integer 0),
    App(Fn("x", int, Op(Var("x"), Plus, Var("x"))),
    Seq(Assign(Loc "a", Op(Deref(Loc "a"), Plus, Integer 1)), Deref(Loc "a"))
    )
);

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
