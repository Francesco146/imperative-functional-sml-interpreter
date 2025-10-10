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

val fact_v = RecV("f", FactBody)  (* Using RecV -> expands to CBV-safe fix *)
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

val _ = println_colored (bright_green) "\n===== FINE TEST RECURSIONE =====\n";
