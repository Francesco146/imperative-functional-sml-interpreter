(* Tests per Fix, Rec, FixV, RecV *)

val _ = println_colored (bold ^ bright_magenta) "\n===== 🧩 TEST RECURSIONE E FIXPOINT =====\n";

(* (fix (fn f => fn z => if z = 0 then 1 else z * f(z-1))) 5 *)
val FactCBN = Fn("f", Types.Arrow(Types.int, Types.int), Fn("z", Types.int,
                    If(Op(Var "z", GTEQ, Integer 1),
                        Op(Var "z", Times, App(Var "f", Op(Var "z", Plus, Integer (~1)))),
                        Integer 1)))
val fact_cbn = Fix FactCBN
val test_fact_cbn = AppCBN(fact_cbn, Integer 5)
val _ = print_colored bright_yellow "\n⋆ Test: "; 
val _ = TextIO.print("Fattoriale (CBN - usando il Fix)\n"); 
val _ = Evaluator.printreduce(test_fact_cbn, []);
val _ = Comparison.comparaSemanticheCBN("Fattoriale CBN", test_fact_cbn, []);


(* (rec f. fn z => if z = 0 then 1 else z * f(z-1)) 5 *)
val FactBody = Fn("f", Types.Arrow(Types.int, Types.int), Fn("z", Types.int,
                    If(Op(Var "z", GTEQ, Integer 1),
                        Op(Var "z", Times, App(Var "f", Op(Var "z", Plus, Integer (~1)))),
                        Integer 1)))

val fact_v = RecV("f", FactBody)  (* Usando RecV -> espande a fix CBV-safe *)
val test_fact_cbv = App(fact_v, Integer 5)
val _ = print_colored bright_yellow "\n⋆ Test: "; val _ = TextIO.print("Fattoriale (CBV-sicura RecV)\n"); val _ = Evaluator.printreduce(test_fact_cbv, []);
val _ = Comparison.comparaSemantiche("Fattoriale CBV-sicura", test_fact_cbv, []);

(* (fix (fn x => x x)) *)
val omega_like = Fix (Fn("x", Types.Arrow(Types.int, Types.int), App(Var "x", Var "x")))
val _ = print_colored bright_yellow "\n⋆ Test: "; 
val _ = TextIO.print("Guardia della Divergenza (small-step dovrebbe lanciare Fail dopo max iterations)\n");
val _ = (SmallStep.set_max_iterations 50);
val _ = (
    print ("Small-step: "); 
    SmallStep.evaluate(omega_like, []); 
    print ("fatto\n")
) handle Fail msg => println_colored red ("  ❌ " ^ msg);

(* Big step CBN: *)
(* (fn x => 5) (while true do skip) *)
val test_diverge_cbn = AppCBN(Fn("x", Types.int, Integer 5), While(Boolean true, Skip))
val _ = print_colored bright_yellow "\n⋆ Test: "; 
val _ = TextIO.print("Divergenza con CBN (big-step CBN dovrebbe terminare)\n"); 
val _ = Evaluator.printreduce(test_diverge_cbn, []);
val _ = Comparison.comparaSemanticheCBN("Divergenza CBN", test_diverge_cbn, []);

val _ = println_colored (bright_green) "\n===== FINE TEST RECURSIONE =====\n";

(* 
(* TODO: sistemare questo test che ora fallisce perchè big-step CBV non ha controlli di divergenza *)
(* Big step CBV: *)
(* (fn x => 5) (while true do skip) *)
val test_diverge_cbv = App(Fn("x", Types.int, Integer 5), While(Boolean true, Skip))
val _ = print_colored bright_yellow "\n⋆ Test: "; 
val _ = TextIO.print("Divergenza con CBV (big-step CBV dovrebbe lanciare errore)\n"); 
val _ = Evaluator.printreduce(test_diverge_cbv, []);
val _ = Comparison.comparaSemantiche("Divergenza CBV", test_diverge_cbv, []);
*)

(* 
(* TODO: sistemare questo test che ora fallisce perchè big-step CBN non ha controlli di divergenza *)
(* (fn x => x + 1) (while true do skip) *)
val test_diverge_cbn2 = AppCBN(Fn("x", Types.int, Op(Var "x", Plus, Integer 1)), While(Boolean true, Skip))
val _ = print_colored bright_yellow "\n⋆ Test: ";
val _ = TextIO.print("Divergenza con CBN 2 (big-step CBN dovrebbe divergere)\n");
val _ = Evaluator.printreduce(test_diverge_cbn2, []);
val _ = Comparison.comparaSemanticheCBN("Divergenza CBN 2", test_diverge_cbn2, []);
val _ = println_colored (bright_green) "\n===== FINE TEST RECURSIONE =====\n";
*)
