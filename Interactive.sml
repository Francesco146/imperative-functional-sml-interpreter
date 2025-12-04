(* Main.sml - Driver principale che carica tutti i moduli ed esegue l'interprete *)
(* =====================================================================
 * BRANCH: did-recursion
 * 
 * Questo branch contiene stub per l'implementazione della ricorsione.
 * Gli studenti devono completare:
 *   - SmallStep.sml: reduce per Fix, FixV
 *   - TypeChecker.sml: infertype' per Fix, FixV
 * 
 * Nota: Rec e RecV sono zucchero sintattico che espande a Fix e FixV.
 * ===================================================================== *)

(* Caricamento moduli *)
load "Int";
load "Bool";
load "Real";

(* Layer 1: Core - Fondamentali senza dipendenze *)
use "src/Core/Types.sml";
open Types;
use "src/Core/Syntax.sml";
open Syntax;

(* Layer 2: Utils - Utility indipendenti *)
use "src/Utils/Colors.sml";
open Colors;
use "src/Utils/Random.sml";
open RandomUtil;
use "src/Utils/Fresh.sml";
open Fresh;
use "src/Utils/ListOps.sml";
open ListOps;

(* Layer 2b: PrettyPrint - Stampa tipi (necessario per Values) *)
use "src/PrettyPrint/PrintType.sml";
open PrintType;

(* Layer 2c: Core Values (richiede PrintType per mostrare signature funzioni) *)
use "src/Core/Values.sml";
open Values;

(* Layer 2d: PrettyPrint - Stampa espressioni *)
use "src/PrettyPrint/PrintExpr.sml";
open PrintExpr;

(* Layer 2e: DivergenceGuard - Protezione divergenza *)
use "src/Utils/DivergenceGuard.sml";
open DivergenceGuard;

(* Layer 3: PrettyPrint - Stampa store *)
use "src/PrettyPrint/PrintStore.sml";
open PrintStore;

(* Layer 4: Operations - Logica di valutazione condivisa (operazioni base) *)
use "src/Operations/Operators.sml";
open Operators;
use "src/Operations/Records.sml";
open Records;
use "src/Operations/Fixpoint.sml";
open Fixpoint;

(* Layer 5: Semantics - Store operations (needed by TypeChecker) *)
use "src/Semantics/Store.sml";
open Store;
use "src/Semantics/Location.sml";
open Location;

(* Layer 6: TypeSystem - Sistema di tipi *)
use "src/TypeSystem/Subtyping.sml";
open Subtyping;
use "src/TypeSystem/TypeChecker.sml";
open TypeChecker;

(* Layer 7: Semantics - Semantica operazionale *)
use "src/Semantics/Substitution.sml";
open Substitution;

(* Layer 7b: Operations - Cast e Valutazione Condivisa (necessita Subtyping e Substitution) *)
use "src/Operations/Casts.sml";
open Casts;
use "src/Operations/SharedEvaluationCore.sml";
open SharedEvaluationCore;
use "src/Semantics/SmallStep.sml";
open SmallStep;
use "src/Semantics/BigStepCBV.sml";
open BigStepCBV;
use "src/Semantics/BigStepCBN.sml";
open BigStepCBN;

(* Layer 8: Evaluation - Valutazione e confronto *)
use "src/Evaluation/Evaluator.sml";
open Evaluator;
use "src/Evaluation/Comparison.sml";
open Comparison;

val _ = TextIO.print("\n");
val _ = println_colored (bold ^ bright_cyan)   "══════════════════════════════════════════════════";
val _ = println_colored (bold ^ bright_yellow) "   INTERPRETE SML - ESERCIZIO RICORSIONE";
val _ = println_colored (bold ^ bright_cyan)   "══════════════════════════════════════════════════";
val _ = TextIO.print("\n");
val _ = println_colored bright_white "Completa l'implementazione in:";
val _ = println_colored bright_yellow "  - src/Semantics/SmallStep.sml (reduce per Fix, FixV)";
val _ = println_colored bright_yellow "  - src/TypeSystem/TypeChecker.sml (infertype' per Fix, FixV)";
val _ = TextIO.print("\n");
val _ = println_colored bright_white "Regole chiave:";
val _ = println_colored bright_cyan "  Fix:  fix e → e (fix e)  usando AppCBN";
val _ = println_colored bright_cyan "  FixV: fixv e → e (fn z. (fixv e) z)  usando wrapper";
val _ = TextIO.print("\n");

(* ===== TEST PER RICORSIONE ===== *)
val _ = println_colored (bold ^ bright_magenta) "\n===== 🧪 TEST RICORSIONE =====\n";

(* Definizione fattoriale per Fix (CBN) *)
val FactCBN = Fn("f", Types.Arrow(Types.int, Types.int), 
                  Fn("z", Types.int,
                      If(Op(Var "z", GTEQ, Integer 1),
                          Op(Var "z", Times, App(Var "f", Op(Var "z", Plus, Integer (~1)))),
                          Integer 1)));

(* Test 1: Fattoriale con Fix (CBN) - 5! = 120 *)
val fact_cbn = Fix FactCBN;
val test_fact_cbn = AppCBN(fact_cbn, Integer 5);
val _ = print_colored bright_yellow "\n⚡ Test 1: ";
val _ = TextIO.print("Fattoriale 5 con Fix (CBN) - atteso 120\n");
val _ = (printreduce(test_fact_cbn, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 2: Fattoriale con Fix (CBN) - 0! = 1 *)
val test_fact_zero = AppCBN(fact_cbn, Integer 0);
val _ = print_colored bright_yellow "\n⚡ Test 2: ";
val _ = TextIO.print("Fattoriale 0 con Fix (CBN) - atteso 1\n");
val _ = (printreduce(test_fact_zero, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Definizione fattoriale per FixV/RecV (CBV) *)
val FactBody = Fn("f", Types.Arrow(Types.int, Types.int), 
                   Fn("z", Types.int,
                       If(Op(Var "z", GTEQ, Integer 1),
                           Op(Var "z", Times, App(Var "f", Op(Var "z", Plus, Integer (~1)))),
                           Integer 1)));

(* Test 3: Fattoriale con RecV (CBV-safe) - 5! = 120 *)
val fact_v = RecV("f", FactBody);
val test_fact_cbv = App(fact_v, Integer 5);
val _ = print_colored bright_yellow "\n⚡ Test 3: ";
val _ = TextIO.print("Fattoriale 5 con RecV (CBV) - atteso 120\n");
val _ = (printreduce(test_fact_cbv, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 4: Somma da 1 a n con ricorsione *)
val SumBody = Fn("sum", Types.Arrow(Types.int, Types.int),
                 Fn("n", Types.int,
                     If(Op(Var "n", GTEQ, Integer 1),
                         Op(Var "n", Plus, App(Var "sum", Op(Var "n", Plus, Integer (~1)))),
                         Integer 0)));
val sum_fn = RecV("sum", SumBody);
val test_sum = App(sum_fn, Integer 4);  (* 1+2+3+4 = 10 *)
val _ = print_colored bright_yellow "\n⚡ Test 4: ";
val _ = TextIO.print("Somma 1..4 con RecV - atteso 10\n");
val _ = (printreduce(test_sum, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 5: Fibonacci (più complesso) *)
val FibBody = Fn("fib", Types.Arrow(Types.int, Types.int),
                 Fn("n", Types.int,
                     If(Op(Var "n", LTEQ, Integer 1),
                         Var "n",
                         Op(App(Var "fib", Op(Var "n", Plus, Integer (~1))),
                            Plus,
                            App(Var "fib", Op(Var "n", Plus, Integer (~2)))))));
val fib_fn = RecV("fib", FibBody);
val test_fib = App(fib_fn, Integer 6);  (* fib(6) = 8 *)
val _ = print_colored bright_yellow "\n⚡ Test 5: ";
val _ = TextIO.print("Fibonacci 6 con RecV - atteso 8\n");
val _ = (printreduce(test_fib, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 6: Controllo divergenza *)
val omega_like = Fix (Fn("x", Types.Arrow(Types.int, Types.int), App(Var "x", Var "x")));
val _ = print_colored bright_yellow "\n⚡ Test 6: ";
val _ = TextIO.print("Guardia divergenza (fix (fn x => x x))\n");
val _ = DivergenceGuard.set_smallstep_max 50;
val _ = (
    let val (result, store) = SmallStep.evaluate(omega_like, [])
    in println_colored bright_red "  ❌ Non dovrebbe terminare!"
    end
) handle Fail msg => println_colored bright_green ("  ✅ Divergenza catturata: limite iterazioni");

(* Ripristina il limite *)
val _ = DivergenceGuard.set_all_max 1000;

(* Test 7: CBN evita divergenza quando argomento non usato *)
val test_diverge_cbn = AppCBN(Fn("x", Types.int, Integer 5), While(Boolean true, Skip));
val _ = print_colored bright_yellow "\n⚡ Test 7: ";
val _ = TextIO.print("CBN con argomento divergente non usato - atteso 5\n");
val _ = (printreduce(test_diverge_cbn, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

val _ = TextIO.print("\n\n");
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = println_colored (bold ^ bright_green) "   FINE TEST - Verifica i risultati sopra";
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = TextIO.print("\n");
