(* Main.sml - Driver principale che carica tutti i moduli ed esegue l'interprete *)
(* =====================================================================
 * BRANCH: did-basic-operators
 * 
 * Questo branch contiene stub per l'implementazione degli operatori.
 * Gli studenti devono completare:
 *   - SmallStep.sml: reduce per Op e Not
 *   - TypeChecker.sml: infertype' per Op e Not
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
val _ = println_colored (bold ^ bright_yellow) "   INTERPRETE SML - ESERCIZIO OPERATORI";
val _ = println_colored (bold ^ bright_cyan)   "══════════════════════════════════════════════════";
val _ = TextIO.print("\n");
val _ = println_colored bright_white "Completa l'implementazione in:";
val _ = println_colored bright_yellow "  - src/Semantics/SmallStep.sml (reduce per Op e Not)";
val _ = println_colored bright_yellow "  - src/TypeSystem/TypeChecker.sml (infertype' per Op e Not)";
val _ = TextIO.print("\n");

(* ===== TEST PER OPERATORI BASE ===== *)
val _ = println_colored (bold ^ bright_magenta) "\n===== 🧪 TEST OPERATORI BASE =====\n";

(* Test 1: Addizione *)
val test_add = Op(Integer 5, Plus, Integer 3);
val _ = print_colored bright_yellow "\n⚡ Test 1: ";
val _ = TextIO.print("5 + 3\n");
val _ = (printreduce(test_add, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 2: Sottrazione *)
val test_sub = Op(Integer 10, Minus, Integer 4);
val _ = print_colored bright_yellow "\n⚡ Test 2: ";
val _ = TextIO.print("10 - 4\n");
val _ = (printreduce(test_sub, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 3: Moltiplicazione *)
val test_mul = Op(Integer 6, Times, Integer 7);
val _ = print_colored bright_yellow "\n⚡ Test 3: ";
val _ = TextIO.print("6 * 7\n");
val _ = (printreduce(test_mul, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 4: Divisione *)
val test_div = Op(Integer 15, Div, Integer 3);
val _ = print_colored bright_yellow "\n⚡ Test 4: ";
val _ = TextIO.print("15 / 3\n");
val _ = (printreduce(test_div, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 5: Modulo *)
val test_mod = Op(Integer 17, Mod, Integer 5);
val _ = print_colored bright_yellow "\n⚡ Test 5: ";
val _ = TextIO.print("17 mod 5\n");
val _ = (printreduce(test_mod, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 6: Confronto < *)
val test_lt = Op(Integer 3, LT, Integer 5);
val _ = print_colored bright_yellow "\n⚡ Test 6: ";
val _ = TextIO.print("3 < 5\n");
val _ = (printreduce(test_lt, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 7: Confronto >= *)
val test_gteq = Op(Integer 5, GTEQ, Integer 5);
val _ = print_colored bright_yellow "\n⚡ Test 7: ";
val _ = TextIO.print("5 >= 5\n");
val _ = (printreduce(test_gteq, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 8: Uguaglianza interi *)
val test_eq_int = Op(Integer 42, Eq, Integer 42);
val _ = print_colored bright_yellow "\n⚡ Test 8: ";
val _ = TextIO.print("42 = 42\n");
val _ = (printreduce(test_eq_int, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 9: And logico *)
val test_and = Op(Boolean true, And, Boolean false);
val _ = print_colored bright_yellow "\n⚡ Test 9: ";
val _ = TextIO.print("true and false\n");
val _ = (printreduce(test_and, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 10: Or logico *)
val test_or = Op(Boolean true, Or, Boolean false);
val _ = print_colored bright_yellow "\n⚡ Test 10: ";
val _ = TextIO.print("true or false\n");
val _ = (printreduce(test_or, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 11: Not *)
val test_not = Not(Boolean true);
val _ = print_colored bright_yellow "\n⚡ Test 11: ";
val _ = TextIO.print("not true\n");
val _ = (printreduce(test_not, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 12: Espressione composta *)
val test_compound = Op(Op(Integer 2, Plus, Integer 3), Times, Op(Integer 4, Minus, Integer 1));
val _ = print_colored bright_yellow "\n⚡ Test 12: ";
val _ = TextIO.print("(2 + 3) * (4 - 1)\n");
val _ = (printreduce(test_compound, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 13: Confronto e booleani *)
val test_compare_and = Op(Op(Integer 5, GT, Integer 3), And, Op(Integer 2, LT, Integer 10));
val _ = print_colored bright_yellow "\n⚡ Test 13: ";
val _ = TextIO.print("(5 > 3) and (2 < 10)\n");
val _ = (printreduce(test_compare_and, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

val _ = TextIO.print("\n\n");
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = println_colored (bold ^ bright_green) "   FINE TEST - Verifica i risultati sopra";
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = TextIO.print("\n");
