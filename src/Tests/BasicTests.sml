(* Test di base *)

val _ = println_colored (bold ^ bright_magenta) "\n===== 🧪 TEST OPERAZIONI BASE =====\n";

(* 1. Operazioni Aritmetiche Semplici *)
val test1 = Syntax.Op(Syntax.Integer 5, Syntax.Plus, Syntax.Integer 3);  (* 5 + 3 *)
val store1 = [];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Operazioni Aritmetiche Semplici\n");
val _ = printreduce(test1, store1);
val _ = comparaSemantiche("Operazioni Aritmetiche Semplici", test1, store1);

(* 2. Assegnamento e Dereferenziamento *)
val test2 = Syntax.Seq(
                Syntax.Assign("x", Syntax.Integer 10), 
                Syntax.Deref("x")
            );  (* x := 10; !x *)
val store2 = [("x", 0)];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Assegnamento e Dereferenziamento\n");
val _ = printreduce(test2, store2);
val _ = comparaSemantiche("Assegnamento e Dereferenziamento", test2, store2);

(* 3. Esecuzione Sequenziale *)
(* x := 5; y := 10; z := (!x + !y) *)
val test3 = Syntax.Seq(
                Syntax.Assign("x", Syntax.Integer 5), 
                Syntax.Seq(
                    Syntax.Assign("y", Syntax.Integer 10),
                    Syntax.Assign("z", Syntax.Op(Syntax.Deref("x"), Syntax.Plus, Syntax.Deref("y")))
                )
            );
val store3 = [("x", 0), ("y", 0), ("z", 0)];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Esecuzione Sequenziale\n");
val _ = printreduce(test3, store3);
val _ = comparaSemantiche("Esecuzione Sequenziale", test3, store3);

(* 4. Condizionale (Ramo Vero) *)
(* if 5 >= 3 then x := 10 else x := 20 *)
val test4 = Syntax.If(Syntax.Op(Syntax.Integer 5, Syntax.GTEQ, Syntax.Integer 3), 
                Syntax.Assign("x", Syntax.Integer 10), 
                Syntax.Assign("x", Syntax.Integer 20)
            );
val store4 = [("x", 0)];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Condizionale (Ramo Vero)\n");
val _ = printreduce(test4, store4);
val _ = comparaSemantiche("Condizionale (Ramo Vero)", test4, store4);

(* 5. Somma tramite While *)
(* i := 3; sum := 0; while i >= 1 do sum := sum + i; i := i - 1 *)
val test5 = Syntax.Seq(
                Syntax.Assign("i", Syntax.Integer 3),
                Syntax.Seq(
                    Syntax.Assign("sum", Syntax.Integer 0),
                    Syntax.While(Syntax.Op(Syntax.Deref("i"), Syntax.GTEQ, Syntax.Integer 1),
                        Syntax.Seq(
                            Syntax.Assign("sum", Syntax.Op(Syntax.Deref("sum"), Syntax.Plus, Syntax.Deref("i"))),
                            Syntax.Assign("i", Syntax.Op(Syntax.Deref("i"), Syntax.Plus, Syntax.Integer ~1))
                        )
                    )
                )
            );
val store5 = [("i", 0), ("sum", 0)];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Somma tramite While\n");
val _ = printreduce(test5, store5);
val _ = comparaSemantiche("Somma tramite While (sum = 6)", test5, store5);

(* let y : int = 1 + 2 in !x + y *)
val testLet1 = Syntax.Let("y", int, Syntax.Op(Syntax.Integer 1, Syntax.Plus, Syntax.Integer 2), 
                   Syntax.Op(Syntax.Deref("x"), Syntax.Plus, Syntax.Var("y")));
val storeLet1 = [("x", 10)];
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Let\n");
val _ = printreduce(testLet1, storeLet1);
val _ = comparaSemantiche("Let", testLet1, storeLet1);

(* (fn x : int => x + 1) 8 *)
val testFn1 = Syntax.App(Syntax.Fn("x", int, Syntax.Op(Syntax.Var("x"), Syntax.Plus, Syntax.Integer 1)), Syntax.Integer 8);
val storeFn1 = [];
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Applicazione di Funzione\n");
val _ = printreduce(testFn1, storeFn1);
val _ = comparaSemantiche("Applicazione di Funzione", testFn1, storeFn1);

(* let inc : int -> int = fn x : int => x + 1 in inc 5 *)
val testHOF = Syntax.Let("inc", Arrow(int, int), 
                  Syntax.Fn("x", int, Syntax.Op(Syntax.Var("x"), Syntax.Plus, Syntax.Integer 1)),
                  Syntax.App(Syntax.Var("inc"), Syntax.Integer 5));
val storeHOF = [];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Funzioni di ordine superiore\n");
val _ = printreduce(testHOF, storeHOF);
val _ = comparaSemantiche("Funzioni di ordine superiore", testHOF, storeHOF);

(* let temp : int = !x in (x := temp + 10; temp) *)
val testLetState = Syntax.Let("temp", int, Syntax.Deref("x"),
                       Syntax.Seq(Syntax.Assign("x", Syntax.Op(Syntax.Var("temp"), Syntax.Plus, Syntax.Integer 10)),
                           Syntax.Var("temp")));
val storeLetState = [("x", 5)];
val _ = print_colored bright_yellow "\n⚡ Test: "; 
val _ = TextIO.print("Let con State\n");
val _ = printreduce(testLetState, storeLetState);
val _ = comparaSemantiche("Let con State", testLetState, storeLetState);

(* Test di tipo errato: applicazione di funzione con argomento sbagliato *)
(* let y : int = 5 in (fn x : int => x + 1) (y >= 0) *)
val testBadApp = Syntax.Let("y", int, Syntax.Integer 5,
                      Syntax.App(Syntax.Fn("x", int, Syntax.Op(Syntax.Var("x"), Syntax.Plus, Syntax.Integer 1)),
                          Syntax.Op(Syntax.Var("y"), Syntax.GTEQ, Syntax.Integer 0)));
val storeBadApp = [];
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Applicazione di Funzione con Argomento Sbagliato\n");
val _ = printreduce(testBadApp, storeBadApp);
val _ = comparaSemantiche("Applicazione di Funzione con Argomento Sbagliato", testBadApp, storeBadApp);
