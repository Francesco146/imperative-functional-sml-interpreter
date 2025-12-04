(* Main.sml - Driver principale che carica tutti i moduli ed esegue l'interprete *)
(* =====================================================================
 * BRANCH: did-subtyping
 * 
 * Questo branch contiene stub per l'implementazione del sottotipaggio.
 * Gli studenti devono completare:
 *   - Subtyping.sml: funzione subtype (relazione di sottotipo)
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
val _ = println_colored (bold ^ bright_yellow) "   INTERPRETE SML - ESERCIZIO SOTTOTIPAGGIO";
val _ = println_colored (bold ^ bright_cyan)   "══════════════════════════════════════════════════";
val _ = TextIO.print("\n");
val _ = println_colored bright_white "Completa l'implementazione in:";
val _ = println_colored bright_yellow "  - src/TypeSystem/Subtyping.sml (funzione subtype)";
val _ = TextIO.print("\n");
val _ = println_colored bright_white "Regole da implementare:";
val _ = println_colored bright_cyan "  1. Riflessività: T <: T";
val _ = println_colored bright_cyan "  2. Tipi base: int <: int, bool <: bool, unit <: unit";
val _ = println_colored bright_cyan "  3. Funzioni: T1'->T2' <: T1->T2 se T1<:T1' e T2'<:T2";
val _ = println_colored bright_cyan "  4. Record: width/depth/permutation subtyping";
val _ = TextIO.print("\n");

(* ===== TEST PER SOTTOTIPAGGIO ===== *)
val _ = println_colored (bold ^ bright_magenta) "\n===== 🧪 TEST SOTTOTIPAGGIO =====\n";

(* Helper per testare subtype *)
fun test_subtype name t1 t2 expected = (
    let 
        val result = (Subtyping.subtype t1 t2) handle Fail _ => false
        val status = if result = expected then "✅" else "❌"
    in
        print_colored bright_yellow ("⚡ " ^ name ^ ": ");
        println_colored (if result = expected then bright_green else bright_red) 
            (status ^ " " ^ PrintType.type_to_string t1 ^ " <: " ^ 
             PrintType.type_to_string t2 ^ " = " ^ Bool.toString result ^
             " (atteso: " ^ Bool.toString expected ^ ")")
    end
);

val _ = println_colored bright_cyan "\n--- Riflessività ---";
val _ = test_subtype "int <: int" Types.int Types.int true;
val _ = test_subtype "bool <: bool" Types.bool Types.bool true;
val _ = test_subtype "unit <: unit" Types.unit Types.unit true;

val _ = println_colored bright_cyan "\n--- Tipi base diversi (non sottotipi) ---";
val _ = test_subtype "int <: bool" Types.int Types.bool false;
val _ = test_subtype "bool <: int" Types.bool Types.int false;
val _ = test_subtype "int <: unit" Types.int Types.unit false;

val _ = println_colored bright_cyan "\n--- Funzioni (riflessività) ---";
val arrow_int_int = Types.Arrow(Types.int, Types.int);
val arrow_bool_bool = Types.Arrow(Types.bool, Types.bool);
val _ = test_subtype "int->int <: int->int" arrow_int_int arrow_int_int true;
val _ = test_subtype "bool->bool <: bool->bool" arrow_bool_bool arrow_bool_bool true;

val _ = println_colored bright_cyan "\n--- Record width subtyping ---";
val rec_xy = Types.RecordType [("x", Types.int), ("y", Types.int)];
val rec_x = Types.RecordType [("x", Types.int)];
val rec_xyz = Types.RecordType [("x", Types.int), ("y", Types.int), ("z", Types.int)];
val _ = test_subtype "{x,y} <: {x}" rec_xy rec_x true;
val _ = test_subtype "{x,y,z} <: {x,y}" rec_xyz rec_xy true;
val _ = test_subtype "{x,y,z} <: {x}" rec_xyz rec_x true;
val _ = test_subtype "{x} <: {x,y}" rec_x rec_xy false;

val _ = println_colored bright_cyan "\n--- Record permutation ---";
val rec_yx = Types.RecordType [("y", Types.int), ("x", Types.int)];
val _ = test_subtype "{x,y} <: {y,x}" rec_xy rec_yx true;
val _ = test_subtype "{y,x} <: {x,y}" rec_yx rec_xy true;

val _ = println_colored bright_cyan "\n--- Funzioni con record (covarianza risultato) ---";
(* Se {x,y} <: {x}, allora (T -> {x,y}) <: (T -> {x}) - covarianza *)
val fn_to_xy = Types.Arrow(Types.int, rec_xy);
val fn_to_x = Types.Arrow(Types.int, rec_x);
val _ = test_subtype "(int->{x,y}) <: (int->{x})" fn_to_xy fn_to_x true;
val _ = test_subtype "(int->{x}) <: (int->{x,y})" fn_to_x fn_to_xy false;

val _ = println_colored bright_cyan "\n--- Funzioni con record (controvarianza argomento) ---";
(* Se {x,y} <: {x}, allora ({x} -> T) <: ({x,y} -> T) - controvarianza *)
val fn_from_x = Types.Arrow(rec_x, Types.int);
val fn_from_xy = Types.Arrow(rec_xy, Types.int);
val _ = test_subtype "({x}->int) <: ({x,y}->int)" fn_from_x fn_from_xy true;
val _ = test_subtype "({x,y}->int) <: ({x}->int)" fn_from_xy fn_from_x false;

val _ = println_colored bright_cyan "\n--- Test combinato covarianza/controvarianza ---";
(* ({x}->int) <: ({x,y}->int) per controvarianza
   e se il risultato fosse {x,y} vs {x} avremmo covarianza *)
val fn_x_to_xy = Types.Arrow(rec_x, rec_xy);
val fn_xy_to_x = Types.Arrow(rec_xy, rec_x);
val _ = test_subtype "({x}->{x,y}) <: ({x,y}->{x})" fn_x_to_xy fn_xy_to_x true;

val _ = println_colored bright_cyan "\n--- Test con programmi reali ---";

(* Record con proiezione *)
val recordProg =
    Let("r", RecordType [("flag", bool), ("n", int)],
        Record([("flag", Boolean true), ("n", Integer 5)]),
        App(
            Fn("rec", RecordType [("flag", bool), ("n", int)],
                If(Proj("flag", Var "rec"), Op(Proj("n", Var "rec"), Plus, Integer 1), Integer 0)
            ),
            Var "r"
        )
    );
val _ = print_colored bright_yellow "\n⚡ Programma con record e proiezione: ";
val _ = (printreduce(recordProg, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Downcast record *)
val castTest = Let("r", RecordType [("a", int), ("b", int)],
                    Record([("a", Integer 5), ("b", Integer 10)]),
                    Proj("a", Cast(RecordType [("a", int)], Var "r"))
                );
val _ = print_colored bright_yellow "\n⚡ Downcast Record: ";
val _ = (printreduce(castTest, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

(* Funzione con argomento record più ricco *)
val fDef = Let("f", Arrow(RecordType [("p", int)], RecordType [("a", int),("b", int)]),
                Fn("x", RecordType [("p", int)], Record([("a", Proj("p", Var "x")), ("b", Integer 28)])),
                App(Var "f", Record([("p", Integer 7)]))
            );
val _ = print_colored bright_yellow "\n⚡ Covarianza risultato funzione: ";
val _ = (printreduce(fDef, []) 
         handle Fail msg => println_colored bright_red ("  ❌ " ^ msg));

val _ = TextIO.print("\n\n");
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = println_colored (bold ^ bright_green) "   FINE TEST - Verifica i risultati sopra";
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = TextIO.print("\n");
