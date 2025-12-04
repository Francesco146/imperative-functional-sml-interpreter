(* Main.sml - Driver principale che carica tutti i moduli ed esegue l'interprete *)
(* =====================================================================
 * BRANCH: did-concurrency
 * 
 * Questo branch contiene stub per l'implementazione della concorrenza.
 * Gli studenti devono completare:
 *   - SmallStep.sml: reduce per Choice, Parallel, Await
 *   - TypeChecker.sml: infertype' per Choice, Parallel, Await
 * 
 * Concetti chiave:
 *   - Choice: Scelta non-deterministica (solo UN ramo eseguito)
 *   - Parallel: Interleaving (scheduling non-deterministico)
 *   - Await: Sezione critica atomica (mutua esclusione)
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
val _ = println_colored (bold ^ bright_yellow) "   INTERPRETE SML - ESERCIZIO CONCORRENZA";
val _ = println_colored (bold ^ bright_cyan)   "══════════════════════════════════════════════════";
val _ = TextIO.print("\n");
val _ = println_colored bright_white "Completa l'implementazione in:";
val _ = println_colored bright_yellow "  - src/Semantics/SmallStep.sml (reduce per Choice, Parallel, Await)";
val _ = println_colored bright_yellow "  - src/TypeSystem/TypeChecker.sml (infertype' per Choice, Parallel, Await)";
val _ = TextIO.print("\n");
val _ = println_colored bright_white "Semantica chiave:";
val _ = println_colored bright_cyan "  Choice:   Uno dei due rami, scelto non-deterministicamente";
val _ = println_colored bright_cyan "  Parallel: Interleaving - un processo per volta fa un passo";
val _ = println_colored bright_cyan "  Await:    Esecuzione atomica quando guardia vera";
val _ = TextIO.print("\n");

(* ===== TEST PER CONCORRENZA ===== *)
val _ = println_colored (bold ^ bright_magenta) "\n===== 🧪 TEST CONCORRENZA =====\n";

(* Test 1: Choice semplice - uno dei due rami viene eseguito *)
val choice_simple = Choice(Skip, Skip);
val _ = print_colored bright_yellow "\n⚡ Test 1: ";
val _ = TextIO.print("Choice(Skip, Skip) - atteso Skip\n");
val _ = (printreduce(choice_simple, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 2: Parallel semplice - entrambi i processi terminano *)
val parallel_simple = Parallel(Skip, Skip);
val _ = print_colored bright_yellow "\n⚡ Test 2: ";
val _ = TextIO.print("Parallel(Skip, Skip) - atteso Skip\n");
val _ = (printreduce(parallel_simple, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 3: Parallel con assegnamenti - interleaving *)
val x = Loc 0;
val parallel_assign = Parallel(
    Assign(x, Integer 1),
    Assign(x, Integer 2)
);
val store3 = [(0, Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test 3: ";
val _ = TextIO.print("Parallel(x:=1, x:=2) - risultato non-deterministico\n");
val _ = (printreduce(parallel_assign, store3) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 4: Choice con diversi risultati *)
val choice_ops = Choice(
    Assign(x, Integer 10),
    Assign(x, Integer 20)
);
val store4 = [(0, Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test 4: ";
val _ = TextIO.print("Choice(x:=10, x:=20) - uno dei due\n");
val _ = (printreduce(choice_ops, store4) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 5: Await con guardia vera *)
val await_true = Await(Boolean true, Skip);
val _ = print_colored bright_yellow "\n⚡ Test 5: ";
val _ = TextIO.print("Await(true, Skip) - atteso Skip\n");
val _ = (printreduce(await_true, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 6: Await con guardia da valutare *)
val await_expr = Await(Op(Integer 1, LTEQ, Integer 2), Skip);
val _ = print_colored bright_yellow "\n⚡ Test 6: ";
val _ = TextIO.print("Await(1<=2, Skip) - guardia vera, esegue Skip\n");
val _ = (printreduce(await_expr, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 7: Await con assegnamento atomico *)
val y = Loc 1;
val await_assign = Await(
    Op(Deref x, EQUAL, Integer 0),
    Seq(Assign(x, Integer 1), Assign(y, Integer 99))
);
val store7 = [(0, Integer 0), (1, Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test 7: ";
val _ = TextIO.print("Await(!x=0, x:=1; y:=99) - esecuzione atomica\n");
val _ = (printreduce(await_assign, store7) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 8: Parallel con sequenza - più passi *)
val parallel_seq = Parallel(
    Seq(Assign(x, Integer 1), Assign(x, Integer 2)),
    Seq(Assign(y, Integer 3), Assign(y, Integer 4))
);
val store8 = [(0, Integer 0), (1, Integer 0)];
val _ = print_colored bright_yellow "\n⚡ Test 8: ";
val _ = TextIO.print("Parallel((x:=1;x:=2), (y:=3;y:=4)) - interleaving complesso\n");
val _ = (printreduce(parallel_seq, store8) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Test 9: Tipizzazione - Choice deve avere tipi unit *)
val choice_typed = Choice(Skip, Skip);
val _ = print_colored bright_yellow "\n⚡ Test 9: ";
val _ = TextIO.print("Tipo di Choice(Skip, Skip)\n");
val _ = (case TypeChecker.infertype(choice_typed) of
             SOME t => println_colored bright_green ("  ✅ Tipo: " ^ typeToString(t))
           | NONE => println_colored bright_red "  ❌ Tipo non inferito")
        handle Fail msg => println_colored bright_red ("  ❌ " ^ msg);

(* Test 10: Tipizzazione - Parallel deve avere tipi unit *)
val parallel_typed = Parallel(Skip, Assign(x, Integer 1));
val _ = print_colored bright_yellow "\n⚡ Test 10: ";
val _ = TextIO.print("Tipo di Parallel(Skip, x:=1)\n");
val _ = (case TypeChecker.infertype(parallel_typed) of
             SOME t => println_colored bright_green ("  ✅ Tipo: " ^ typeToString(t))
           | NONE => println_colored bright_red "  ❌ Tipo non inferito")
        handle Fail msg => println_colored bright_red ("  ❌ " ^ msg);

(* Test 11: Tipizzazione - Await con tipi corretti *)
val await_typed = Await(Boolean true, Skip);
val _ = print_colored bright_yellow "\n⚡ Test 11: ";
val _ = TextIO.print("Tipo di Await(true, Skip)\n");
val _ = (case TypeChecker.infertype(await_typed) of
             SOME t => println_colored bright_green ("  ✅ Tipo: " ^ typeToString(t))
           | NONE => println_colored bright_red "  ❌ Tipo non inferito")
        handle Fail msg => println_colored bright_red ("  ❌ " ^ msg);

val _ = TextIO.print("\n\n");
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = println_colored (bold ^ bright_green) "   FINE TEST - Verifica i risultati sopra";
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = TextIO.print("\n");
