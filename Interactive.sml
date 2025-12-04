(* Main.sml - Driver principale che carica tutti i moduli ed esegue l'interprete *)
(* =====================================================================
 * BRANCH: did-references
 * 
 * Questo branch contiene stub per l'implementazione dei riferimenti.
 * Gli studenti devono completare:
 *   - SmallStep.sml: reduce per Ref, Deref, Assign
 *   - TypeChecker.sml: infertype' per Ref, Deref, Assign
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
val _ = println_colored (bold ^ bright_yellow) "   INTERPRETE SML - ESERCIZIO RIFERIMENTI";
val _ = println_colored (bold ^ bright_cyan)   "══════════════════════════════════════════════════";
val _ = TextIO.print("\n");
val _ = println_colored bright_white "Completa l'implementazione in:";
val _ = println_colored bright_yellow "  - src/Semantics/SmallStep.sml (reduce per Ref, Deref, Assign)";
val _ = println_colored bright_yellow "  - src/TypeSystem/TypeChecker.sml (infertype' per Ref, Deref, Assign)";
val _ = TextIO.print("\n");

(* ===== TEST PER RIFERIMENTI ===== *)
val _ = println_colored (bold ^ bright_magenta) "\n===== 🧪 TEST RIFERIMENTI =====\n";

(* Test 1: Dereferenziamento semplice *)
val test_deref = Deref(Loc "x");
val store_deref = [("x", Integer 42)];
val _ = print_colored bright_yellow "\n⚡ Test 1: ";
val _ = TextIO.print("!x (con x = 42)\n");
val _ = (printreduce(test_deref, store_deref) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 2: Assegnamento semplice *)
val test_assign = Assign(Loc "x", Integer 10);
val store_assign = [("x", Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test 2: ";
val _ = TextIO.print("x := 10 (con x = 0)\n");
val _ = (printreduce(test_assign, store_assign) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 3: Assegnamento e dereferenziamento *)
val test_assign_deref = Seq(Assign(Loc "x", Integer 10), Deref(Loc "x"));
val store_assign_deref = [("x", Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test 3: ";
val _ = TextIO.print("x := 10; !x\n");
val _ = (printreduce(test_assign_deref, store_assign_deref) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 4: Assegnamento con espressione *)
val test_assign_expr = Assign(Loc "x", Op(Integer 5, Plus, Integer 3));
val store_assign_expr = [("x", Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test 4: ";
val _ = TextIO.print("x := 5 + 3\n");
val _ = (printreduce(test_assign_expr, store_assign_expr) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 5: Allocazione dinamica con ref *)
val test_ref = Ref(Integer 42);
val _ = print_colored bright_yellow "\n⚡ Test 5: ";
val _ = TextIO.print("ref 42 (alloca nuova locazione)\n");
val _ = (printreduce(test_ref, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 6: Allocazione e dereferenziazione *)
val test_ref_deref = Let("r", Types.Ref Types.int, 
                          Ref(Integer 42),
                          Deref(Var "r"));
val _ = print_colored bright_yellow "\n⚡ Test 6: ";
val _ = TextIO.print("let r = ref 42 in !r\n");
val _ = (printreduce(test_ref_deref, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 7: Allocazione e assegnamento *)
val test_ref_assign = Let("r", Types.Ref Types.int,
                           Ref(Integer 10),
                           Seq(Assign(Var "r", Integer 20),
                               Deref(Var "r")));
val _ = print_colored bright_yellow "\n⚡ Test 7: ";
val _ = TextIO.print("let r = ref 10 in (r := 20; !r)\n");
val _ = (printreduce(test_ref_assign, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 8: Incremento attraverso riferimento *)
val test_increment = Seq(
    Assign(Loc "x", Op(Deref(Loc "x"), Plus, Integer 1)),
    Deref(Loc "x")
);
val store_increment = [("x", Integer 5)];
val _ = print_colored bright_yellow "\n⚡ Test 8: ";
val _ = TextIO.print("x := !x + 1; !x (con x = 5, atteso 6)\n");
val _ = (printreduce(test_increment, store_increment) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 9: Aliasing - due variabili sullo stesso riferimento *)
val test_alias = Let("r", Types.Ref Types.int,
                      Ref(Integer 5),
                      Let("s", Types.Ref Types.int,
                          Var "r",
                          Seq(Assign(Var "s", Integer 10),
                              Deref(Var "r"))));
val _ = print_colored bright_yellow "\n⚡ Test 9: ";
val _ = TextIO.print("let r = ref 5 in let s = r in (s := 10; !r) -- atteso 10 (aliasing)\n");
val _ = (printreduce(test_alias, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 10: Multipli riferimenti *)
val test_multi_ref = Let("r1", Types.Ref Types.int,
                          Ref(Integer 1),
                          Let("r2", Types.Ref Types.int,
                              Ref(Integer 2),
                              Op(Deref(Var "r1"), Plus, Deref(Var "r2"))));
val _ = print_colored bright_yellow "\n⚡ Test 10: ";
val _ = TextIO.print("let r1 = ref 1 in let r2 = ref 2 in !r1 + !r2 -- atteso 3\n");
val _ = (printreduce(test_multi_ref, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

val _ = TextIO.print("\n\n");
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = println_colored (bold ^ bright_green) "   FINE TEST - Verifica i risultati sopra";
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = TextIO.print("\n");
