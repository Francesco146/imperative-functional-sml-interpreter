(* Main.sml - Driver principale che carica tutti i moduli ed esegue l'interprete *)
(* =====================================================================
 * BRANCH: did-conditionals
 * 
 * Questo branch contiene stub per l'implementazione dei condizionali.
 * Gli studenti devono completare:
 *   - SmallStep.sml: reduce per If e While
 *   - TypeChecker.sml: infertype' per If e While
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
val _ = println_colored (bold ^ bright_yellow) "   INTERPRETE SML - ESERCIZIO CONDIZIONALI";
val _ = println_colored (bold ^ bright_cyan)   "══════════════════════════════════════════════════";
val _ = TextIO.print("\n");
val _ = println_colored bright_white "Completa l'implementazione in:";
val _ = println_colored bright_yellow "  - src/Semantics/SmallStep.sml (reduce per If e While)";
val _ = println_colored bright_yellow "  - src/TypeSystem/TypeChecker.sml (infertype' per If e While)";
val _ = TextIO.print("\n");

(* ===== TEST PER CONDIZIONALI ===== *)
val _ = println_colored (bold ^ bright_magenta) "\n===== 🧪 TEST CONDIZIONALI =====\n";

(* Test 1: If con condizione true *)
val test_if_true = If(Boolean true, Integer 1, Integer 2);
val _ = print_colored bright_yellow "\n⚡ Test 1: ";
val _ = TextIO.print("if true then 1 else 2\n");
val _ = (printreduce(test_if_true, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 2: If con condizione false *)
val test_if_false = If(Boolean false, Integer 1, Integer 2);
val _ = print_colored bright_yellow "\n⚡ Test 2: ";
val _ = TextIO.print("if false then 1 else 2\n");
val _ = (printreduce(test_if_false, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 3: If con condizione da ridurre *)
val test_if_reduce = If(Op(Integer 5, GT, Integer 3), Integer 10, Integer 20);
val _ = print_colored bright_yellow "\n⚡ Test 3: ";
val _ = TextIO.print("if 5 > 3 then 10 else 20\n");
val _ = (printreduce(test_if_reduce, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 4: If annidati *)
val test_if_nested = If(Boolean true, 
                        If(Boolean false, Integer 1, Integer 2), 
                        Integer 3);
val _ = print_colored bright_yellow "\n⚡ Test 4: ";
val _ = TextIO.print("if true then (if false then 1 else 2) else 3\n");
val _ = (printreduce(test_if_nested, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 5: If con assegnamento *)
val test_if_assign = If(Op(Integer 5, GTEQ, Integer 3), 
                        Assign(Loc "x", Integer 10), 
                        Assign(Loc "x", Integer 20));
val store_if_assign = [("x", Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test 5: ";
val _ = TextIO.print("if 5 >= 3 then x := 10 else x := 20\n");
val _ = (printreduce(test_if_assign, store_if_assign) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 6: While semplice - conta fino a 0 *)
val test_while_simple = Seq(
    Assign(Loc "i", Integer 3),
    While(Op(Deref(Loc "i"), GT, Integer 0),
          Assign(Loc "i", Op(Deref(Loc "i"), Minus, Integer 1)))
);
val store_while = [("i", Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test 6: ";
val _ = TextIO.print("i := 3; while i > 0 do i := i - 1\n");
val _ = (printreduce(test_while_simple, store_while) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 7: While con accumulatore - somma da 1 a 3 *)
val test_while_sum = Seq(
    Assign(Loc "i", Integer 3),
    Seq(
        Assign(Loc "sum", Integer 0),
        While(Op(Deref(Loc "i"), GTEQ, Integer 1),
            Seq(
                Assign(Loc "sum", Op(Deref(Loc "sum"), Plus, Deref(Loc "i"))),
                Assign(Loc "i", Op(Deref(Loc "i"), Minus, Integer 1))
            )
        )
    )
);
val store_while_sum = [("i", Integer 0), ("sum", Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test 7: ";
val _ = TextIO.print("i := 3; sum := 0; while i >= 1 do (sum := sum + i; i := i - 1)\n");
val _ = print_colored bright_cyan "  Risultato atteso: sum = 6\n";
val _ = (printreduce(test_while_sum, store_while_sum) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 8: While che non esegue mai il corpo *)
val test_while_zero = While(Boolean false, Assign(Loc "x", Integer 999));
val store_while_zero = [("x", Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test 8: ";
val _ = TextIO.print("while false do x := 999 (x deve rimanere 0)\n");
val _ = (printreduce(test_while_zero, store_while_zero) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

val _ = TextIO.print("\n\n");
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = println_colored (bold ^ bright_green) "   FINE TEST - Verifica i risultati sopra";
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = TextIO.print("\n");
