(* Test di base *)

val _ = println_colored (bold ^ bright_magenta) "\n===== 🧪 TEST OPERAZIONI BASE =====\n";

(* 1. Operazioni Aritmetiche Semplici *)
val test1 = Op(Integer 5, Plus, Integer 3);  (* 5 + 3 *)
val store1 = [];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Operazioni Aritmetiche Semplici\n");
val _ = printreduce(test1, store1);
val _ = comparaSemantiche("Operazioni Aritmetiche Semplici", test1, store1);

(* 2. Assegnamento e Dereferenziamento *)
val test2 = Seq(
                Assign(Loc "x", Integer 10), 
                Deref(Loc "x")
            );  (* x := 10; !x *)
val store2 = [("x", Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Assegnamento e Dereferenziamento\n");
val _ = printreduce(test2, store2);
val _ = comparaSemantiche("Assegnamento e Dereferenziamento", test2, store2);

(* 3. Esecuzione Sequenziale *)
(* x := 5; y := 10; z := (!x + !y) *)
val test3 = Seq(
                Assign(Loc "x", Integer 5), 
                Seq(
                    Assign(Loc "y", Integer 10),
                    Assign(Loc "z", Op(Deref(Loc "x"), Plus, Deref(Loc "y")))
                )
            );
val store3 = [("x", Integer 0), ("y", Integer 0), ("z", Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Esecuzione Sequenziale\n");
val _ = printreduce(test3, store3);
val _ = comparaSemantiche("Esecuzione Sequenziale", test3, store3);

(* 4. Condizionale (Ramo Vero) *)
(* if 5 >= 3 then x := 10 else x := 20 *)
val test4 = If(Op(Integer 5, GTEQ, Integer 3), 
                Assign(Loc "x", Integer 10), 
                Assign(Loc "x", Integer 20)
            );
val store4 = [("x", Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Condizionale (Ramo Vero)\n");
val _ = printreduce(test4, store4);
val _ = comparaSemantiche("Condizionale (Ramo Vero)", test4, store4);

(* 5. Somma tramite While *)
(* i := 3; sum := 0; while i >= 1 do sum := sum + i; i := i - 1 *)
val test5 = Seq(
                Assign(Loc "i", Integer 3),
                Seq(
                    Assign(Loc "sum", Integer 0),
                    While(Op(Deref(Loc "i"), GTEQ, Integer 1),
                        Seq(
                            Assign(Loc "sum", Op(Deref(Loc "sum"), Plus, Deref(Loc "i"))),
                            Assign(Loc "i", Op(Deref(Loc "i"), Plus, Integer ~1))
                        )
                    )
                )
            );
val store5 = [("i", Integer 0), ("sum", Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Somma tramite While\n");
val _ = printreduce(test5, store5);
val _ = comparaSemantiche("Somma tramite While (sum = 6)", test5, store5);

(* let y : int = 1 + 2 in !x + y *)
val testLet1 = Let("y", int, Op(Integer 1, Plus, Integer 2), 
                   Op(Deref(Loc "x"), Plus, Var("y")));
val storeLet1 = [("x", Integer 10)];
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Let\n");
val _ = printreduce(testLet1, storeLet1);
val _ = comparaSemantiche("Let", testLet1, storeLet1);

(* (fn x : int => x + 1) 8 *)
val testFn1 = App(Fn("x", int, Op(Var("x"), Plus, Integer 1)), Integer 8);
val storeFn1 = [];
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Applicazione di Funzione\n");
val _ = printreduce(testFn1, storeFn1);
val _ = comparaSemantiche("Applicazione di Funzione", testFn1, storeFn1);

(* let inc : int -> int = fn x : int => x + 1 in inc 5 *)
val testHOF = Let("inc", Arrow(int, int), 
                  Fn("x", int, Op(Var("x"), Plus, Integer 1)),
                  App(Var("inc"), Integer 5));
val storeHOF = [];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Funzioni di ordine superiore\n");
val _ = printreduce(testHOF, storeHOF);
val _ = comparaSemantiche("Funzioni di ordine superiore", testHOF, storeHOF);

(* let temp : int = !x in (x := temp + 10; temp) *)
val testLetState = Let("temp", int, Deref(Loc "x"),
                       Seq(Assign(Loc "x", Op(Var("temp"), Plus, Integer 10)),
                           Var("temp")));
val storeLetState = [("x", Integer 5)];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Let con State\n");
val _ = printreduce(testLetState, storeLetState);
val _ = comparaSemantiche("Let con State", testLetState, storeLetState);

(* Test di tipo errato: applicazione di funzione con argomento sbagliato *)
(* let y : int = 5 in (fn x : int => x + 1) (y >= 0) *)
val testBadApp = Let("y", int, Integer 5,
                      App(Fn("x", int, Op(Var("x"), Plus, Integer 1)),
                          Op(Var("y"), GTEQ, Integer 0)));
val storeBadApp = [];
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Applicazione di Funzione con Argomento Sbagliato\n");
val _ = printreduce(testBadApp, storeBadApp);
val _ = comparaSemantiche("Applicazione di Funzione con Argomento Sbagliato", testBadApp, storeBadApp);
