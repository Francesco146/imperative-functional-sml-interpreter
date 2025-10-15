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
val _ = DivergenceGuard.set_smallstep_max 50;
val _ = (
    print ("Small-step: "); 
    SmallStep.evaluate(omega_like, []); 
    print ("fatto\n")
) handle Fail msg => println_colored red ("  ❌ " ^ msg);

(* Ripristina il limite per i test successivi *)
val _ = DivergenceGuard.set_all_max 1000;

(* Big step CBN: *)
(* (fn x => 5) (while true do skip) *)
val test_diverge_cbn = AppCBN(Fn("x", Types.int, Integer 5), While(Boolean true, Skip))
val _ = print_colored bright_yellow "\n⋆ Test: "; 
val _ = TextIO.print("Divergenza con CBN (big-step CBN dovrebbe terminare)\n"); 
val _ = Evaluator.printreduce(test_diverge_cbn, []);
val _ = Comparison.comparaSemanticheCBN("Divergenza CBN", test_diverge_cbn, []);

(* Big step CBV con controllo divergenza *)
val test_diverge_cbv = App(Fn("x", Types.int, Integer 5), While(Boolean true, Skip))
val _ = print_colored bright_yellow "\n⋆ Test: "; 
val _ = TextIO.print("Divergenza con CBV (big-step CBV dovrebbe lanciare errore dopo 50 iterazioni)\n"); 
val _ = DivergenceGuard.set_bigstep_cbv_max 50;
val _ = (
    let val (result, store) = BigStepCBV.eval(test_diverge_cbv, [])
    in (
        print ("Big-step-CBV: "); 
        print (PrintExpr.printexp result); 
        print (" con store "); 
        print (PrintStore.printstore store); 
        print ("\n  Completato (non dovrebbe arrivare qui)\n")
    ) end
) handle Fail msg => println_colored red ("  ❌ " ^ msg);

(* CBN divergence test - dovrebbe divergere perché l'argomento viene usato *)
val test_diverge_cbn2 = AppCBN(Fn("x", Types.int, Op(Var "x", Plus, Integer 1)), While(Boolean true, Skip))
val _ = print_colored bright_yellow "\n⋆ Test: ";
val _ = TextIO.print("Divergenza con CBN 2 (big-step CBN dovrebbe divergere dopo 50 iterazioni)\n");
val _ = DivergenceGuard.set_bigstep_cbn_max 50;
val _ = (
    let val (result, store) = BigStepCBN.eval_cbn(test_diverge_cbn2, [])
    in (
        print ("Big-step-CBN: "); 
        print (PrintExpr.printexp result); 
        print (" con store "); 
        print (PrintStore.printstore store); 
        print ("\n  Completato (non dovrebbe arrivare qui)\n")
    ) end
) handle Fail msg => println_colored red ("  ❌ " ^ msg);

(* Ripristina tutti i limiti *)
val _ = DivergenceGuard.set_all_max 1000;

val _ = println_colored (bright_green) "\n===== FINE TEST RECURSIONE =====\n";
