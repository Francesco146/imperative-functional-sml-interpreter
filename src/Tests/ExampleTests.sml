(* Test di esempio *)

(* ================================ *)
(* ESEMPI DI PROGRAMMI *)
(* ================================ *)

val _ = println_colored (bold ^ bright_cyan) "\n===== ESEMPI DI PROGRAMMI =====\n";

(* Esempio 1: Semplice assegnamento e dereferenziazione *)
val _ = print_colored bright_blue "\n▶ Esempio 1: ";
val _ = TextIO.print("Assegnamento e Dereferenziazione\n");
val p1 = Seq(Assign(Loc "l1", Integer 3), Deref(Loc "l1")); (* l1 := 3; !l1 *)
val s1 = [("l1", Integer 1)];  (* Store iniziale: l1 = 1 *)
val _ = Evaluator.printreduce(p1, s1);

(* Esempio 2: Loop che aggiunge 2 a l2 per ogni valore in l1 *)
val _ = print_colored bright_blue "\n▶ Esempio 2: ";
val _ = TextIO.print("Loop con incrementi\n");
val p2 = Seq(Assign(Loc "l1", Integer 3),
            Seq(Assign(Loc "l2", Integer 0),
                While(Op(Deref(Loc "l1"), GTEQ, Integer 1),
                    Seq(Assign(Loc "l2", Op(Deref(Loc "l2"), Plus, Integer 2)),
                        Assign(Loc "l1", Op(Deref(Loc "l1"), Plus, Integer ~1))))));
(* Questo programma è equivalente a:
    l1 := 3;
    l2 := 0;
    while !l1 >= 1 do
        l2 := !l2 + 2;
        l1 := !l1 - 1
   Alla fine, l2 conterrà 6 (2*3) *)
val s2 = [("l1", Integer 0), ("l2", Integer 0)];  (* Store iniziale: l1 = 0, l2 = 0 *)
val _ = Evaluator.printreduce(p2, s2);

(* Esempio 3: Scelta non-deterministica tra due assegnamenti *)
val _ = print_colored bright_blue "\n▶ Esempio 3: ";
val _ = TextIO.print("Scelta non-deterministica\n");
val p3 = Choice(Assign(Loc "l1", Integer 3), Assign(Loc "l1", Integer 5));
(* Questo programma assegnerà a l1 o il valore 3 o il valore 5, in modo non-deterministico *)
val s3 = [("l1", Integer 0)];  (* Store iniziale: l1 = 0 *)
val _ = Evaluator.printreduce(p3, s3);

(* Esempio 4: Esecuzione parallela di due incrementi *)
val _ = print_colored bright_blue "\n▶ Esempio 4: ";
val _ = TextIO.print("Esecuzione parallela (race condition)\n");
val p4 = Parallel(Assign(Loc "l1", Op(Deref(Loc "l1"), Plus, Integer 1)), 
                  Assign(Loc "l1", Op(Deref(Loc "l1"), Plus, Integer 1)));
(*  Questo programma incrementa l1 di 1 in due processi paralleli. A causa dell'interleaving,
    il valore finale di l1 potrebbe essere 9 (se i due processi eseguono entrambi la lettura di
    l1 quando vale ancora 8) o 10 (se eseguono in sequenza). Questo illustra una potenziale race condition. *)
val s4 = [("l1", Integer 8)];  (* Store iniziale: l1 = 8 *)
val _ = Evaluator.printreduce(p4, s4);

(* Esempio 5: Esecuzione parallela con await atomico *)
val _ = print_colored bright_blue "\n▶ Esempio 5: ";
val _ = TextIO.print("Esecuzione parallela con Await\n");
val p5 = Parallel(Assign(Loc "l", Integer 1), 
                  Await(Op(Deref(Loc "l"), GTEQ, Integer 1), Assign(Loc "l", Integer ~2)));
(*  Questo programma ha un processo che imposta l a 1 e un altro che aspetta che l sia >= 1
    prima di impostarlo a -2. L'await garantisce che la condizione e l'assegnamento vengano
    eseguiti atomicamente, evitando race condition. *)
val s5 = [("l", Integer 0)];  (* Store iniziale: l = 0 *)
val _ = Evaluator.printreduce(p5, s5);

(* Esempio 6: Mutex (sezione critica) *)
val _ = print_colored bright_blue "\n▶ Esempio 6: ";
val _ = TextIO.print("Mutex (sezione critica)\n");
(*
mutex := 1;
x := 0;
await mutex >= 1 protect
    mutex := 0;
    x := x + 1;
    mutex := 1
end
||
await mutex >= 1 protect
    mutex := 0;
    x := x + 2;
    mutex := 1
end 
*)
val mutexExample =
    let
    val initMutex = Assign(Loc "mutex", Integer 1)  (* 1 = libero, 0 = occupato *)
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
