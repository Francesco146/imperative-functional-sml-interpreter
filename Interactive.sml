(* Main.sml - Driver principale che carica tutti i moduli ed esegue l'interprete *)
(* =====================================================================
 * BRANCH: did-functions
 * 
 * Questo branch contiene stub per l'implementazione delle funzioni.
 * Gli studenti devono completare:
 *   - SmallStep.sml: reduce per App, Let
 *   - TypeChecker.sml: infertype' per Fn, App, Let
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
val _ = println_colored (bold ^ bright_yellow) "   INTERPRETE SML - ESERCIZIO FUNZIONI";
val _ = println_colored (bold ^ bright_cyan)   "══════════════════════════════════════════════════";
val _ = TextIO.print("\n");
val _ = println_colored bright_white "Completa l'implementazione in:";
val _ = println_colored bright_yellow "  - src/Semantics/SmallStep.sml (reduce per App, Let)";
val _ = println_colored bright_yellow "  - src/TypeSystem/TypeChecker.sml (infertype' per Fn, App, Let)";
val _ = TextIO.print("\n");

(* ===== TEST PER FUNZIONI ===== *)
val _ = println_colored (bold ^ bright_magenta) "\n===== 🧪 TEST FUNZIONI =====\n";

(* Test 1: Funzione identità *)
val test_id = App(Fn("x", int, Var "x"), Integer 42);
val _ = print_colored bright_yellow "\n⚡ Test 1: ";
val _ = TextIO.print("(fn x:int => x) 42\n");
val _ = (printreduce(test_id, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 2: Funzione incremento *)
val test_inc = App(Fn("x", int, Op(Var "x", Plus, Integer 1)), Integer 5);
val _ = print_colored bright_yellow "\n⚡ Test 2: ";
val _ = TextIO.print("(fn x:int => x + 1) 5\n");
val _ = (printreduce(test_inc, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 3: Funzione con due argomenti (curried) *)
val test_add = App(App(Fn("x", int, Fn("y", int, Op(Var "x", Plus, Var "y"))), Integer 3), Integer 4);
val _ = print_colored bright_yellow "\n⚡ Test 3: ";
val _ = TextIO.print("(fn x:int => fn y:int => x + y) 3 4\n");
val _ = (printreduce(test_add, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 4: Let semplice *)
val test_let = Let("x", int, Integer 10, Op(Var "x", Plus, Integer 5));
val _ = print_colored bright_yellow "\n⚡ Test 4: ";
val _ = TextIO.print("let x:int = 10 in x + 5\n");
val _ = (printreduce(test_let, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 5: Let con espressione *)
val test_let_expr = Let("x", int, Op(Integer 3, Plus, Integer 4), Op(Var "x", Times, Integer 2));
val _ = print_colored bright_yellow "\n⚡ Test 5: ";
val _ = TextIO.print("let x:int = 3 + 4 in x * 2\n");
val _ = (printreduce(test_let_expr, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 6: Let con funzione *)
val test_let_fn = Let("inc", Arrow(int, int), 
                       Fn("x", int, Op(Var "x", Plus, Integer 1)),
                       App(Var "inc", Integer 10));
val _ = print_colored bright_yellow "\n⚡ Test 6: ";
val _ = TextIO.print("let inc:int->int = fn x:int => x + 1 in inc 10\n");
val _ = (printreduce(test_let_fn, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 7: Let annidati *)
val test_let_nested = Let("x", int, Integer 5,
                          Let("y", int, Integer 10,
                              Op(Var "x", Plus, Var "y")));
val _ = print_colored bright_yellow "\n⚡ Test 7: ";
val _ = TextIO.print("let x:int = 5 in let y:int = 10 in x + y\n");
val _ = (printreduce(test_let_nested, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 8: Funzione di ordine superiore *)
val test_hof = Let("apply", Arrow(Arrow(int, int), Arrow(int, int)),
                   Fn("f", Arrow(int, int), Fn("x", int, App(Var "f", Var "x"))),
                   App(App(Var "apply", Fn("n", int, Op(Var "n", Times, Integer 2))), Integer 5));
val _ = print_colored bright_yellow "\n⚡ Test 8: ";
val _ = TextIO.print("let apply = fn f => fn x => f x in apply (fn n => n * 2) 5\n");
val _ = (printreduce(test_hof, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 9: Shadowing di variabili *)
val test_shadow = Let("x", int, Integer 1,
                      Let("x", int, Integer 2,
                          Var "x"));
val _ = print_colored bright_yellow "\n⚡ Test 9: ";
val _ = TextIO.print("let x = 1 in let x = 2 in x (shadowing, atteso 2)\n");
val _ = (printreduce(test_shadow, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 10: Let con stato *)
val test_let_state = Let("temp", int, Deref(Loc "x"),
                         Seq(Assign(Loc "x", Op(Var "temp", Plus, Integer 10)),
                             Var "temp"));
val store_let_state = [("x", Integer 5)];
val _ = print_colored bright_yellow "\n⚡ Test 10: ";
val _ = TextIO.print("let temp = !x in (x := temp + 10; temp) con x=5\n");
val _ = (printreduce(test_let_state, store_let_state) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

val _ = TextIO.print("\n\n");
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = println_colored (bold ^ bright_green) "   FINE TEST - Verifica i risultati sopra";
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = TextIO.print("\n");
