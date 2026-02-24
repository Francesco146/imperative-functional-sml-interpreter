val _ = println_colored (bold ^ bright_cyan) "\n===== ESEMPI DI PROGRAMMI =====\n";

val _ = print_colored bright_blue "\n▶ Esempio 1: ";
val _ = TextIO.print("Assegnamento e Dereferenziazione\n");
val p1 = Seq(Assign(Loc "l1", Integer 3), Deref(Loc "l1")); 
val s1 = [("l1", Integer 1)];  
val _ = Evaluator.printreduce(p1, s1);

val _ = print_colored bright_blue "\n▶ Esempio 2: ";
val _ = TextIO.print("Loop con incrementi\n");
val p2 = Seq(Assign(Loc "l1", Integer 3),
            Seq(Assign(Loc "l2", Integer 0),
                While(Op(Deref(Loc "l1"), GTEQ, Integer 1),
                    Seq(Assign(Loc "l2", Op(Deref(Loc "l2"), Plus, Integer 2)),
                        Assign(Loc "l1", Op(Deref(Loc "l1"), Plus, Integer ~1))))));

val s2 = [("l1", Integer 0), ("l2", Integer 0)];  
val _ = Evaluator.printreduce(p2, s2);

val _ = print_colored bright_blue "\n▶ Esempio 3: ";
val _ = TextIO.print("Scelta non-deterministica\n");
val p3 = Choice(Assign(Loc "l1", Integer 3), Assign(Loc "l1", Integer 5));

val s3 = [("l1", Integer 0)];  
val _ = Evaluator.printreduce(p3, s3);

val _ = print_colored bright_blue "\n▶ Esempio 4: ";
val _ = TextIO.print("Esecuzione parallela (race condition)\n");
val p4 = Parallel(Assign(Loc "l1", Op(Deref(Loc "l1"), Plus, Integer 1)), 
                  Assign(Loc "l1", Op(Deref(Loc "l1"), Plus, Integer 1)));

val s4 = [("l1", Integer 8)];  
val _ = Evaluator.printreduce(p4, s4);

val _ = print_colored bright_blue "\n▶ Esempio 5: ";
val _ = TextIO.print("Esecuzione parallela con Await\n");
val p5 = Parallel(Assign(Loc "l", Integer 1), 
                  Await(Op(Deref(Loc "l"), GTEQ, Integer 1), Assign(Loc "l", Integer ~2)));

val s5 = [("l", Integer 0)];  
val _ = Evaluator.printreduce(p5, s5);

val _ = print_colored bright_blue "\n▶ Esempio 6: ";
val _ = TextIO.print("Mutex (sezione critica)\n");

val mutexExample =
    let
    val initMutex = Assign(Loc "mutex", Integer 1)  
    val acquireMutex = Await(Op(Deref(Loc "mutex"), GTEQ, Integer 1), Assign(Loc "mutex", Integer 0))
    val releaseMutex = Assign(Loc "mutex", Integer 1)
    val criticalSection1 =  Seq(acquireMutex,
                Seq(Assign(Loc "x", Op(Deref(Loc "x"), Plus, Integer 1)), releaseMutex))
    val criticalSection2 =  Seq(acquireMutex,
                Seq(Assign(Loc "x", Op(Deref(Loc "x"), Plus, Integer 2)), releaseMutex))
    in
        Seq(initMutex, Parallel(criticalSection1, criticalSection2))
    end;
val mutexStore = [("mutex", Integer 0), ("x", Integer 0)];
val _ = Evaluator.printreduce(mutexExample, mutexStore);

val _ = TextIO.print("\n");
