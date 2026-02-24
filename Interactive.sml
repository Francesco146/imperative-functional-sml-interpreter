load "Int";
load "Bool";
load "Real";

use "src/Core/Types.sml";
open Types;
use "src/Core/Syntax.sml";
open Syntax;

use "src/Utils/Colors.sml";
open Colors;
use "src/Utils/Random.sml";
open RandomUtil;
use "src/Utils/Fresh.sml";
open Fresh;
use "src/Utils/ListOps.sml";
open ListOps;

use "src/PrettyPrint/PrintType.sml";
open PrintType;

use "src/Core/Values.sml";
open Values;

use "src/PrettyPrint/PrintExpr.sml";
open PrintExpr;

use "src/Utils/DivergenceGuard.sml";
open DivergenceGuard;

use "src/PrettyPrint/PrintStore.sml";
open PrintStore;

use "src/Operations/Operators.sml";
open Operators;
use "src/Operations/Records.sml";
open Records;
use "src/Operations/Fixpoint.sml";
open Fixpoint;

use "src/Semantics/Store.sml";
open Store;
use "src/Semantics/Location.sml";
open Location;

use "src/TypeSystem/Subtyping.sml";
open Subtyping;
use "src/TypeSystem/TypeChecker.sml";
open TypeChecker;

use "src/Semantics/Substitution.sml";
open Substitution;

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

use "src/Evaluation/Evaluator.sml";
open Evaluator;
use "src/Evaluation/Comparison.sml";
open Comparison;

val _ = TextIO.print("\n");
val _ = println_colored (bold ^ bright_cyan)   "══════════════════════════════════════════════════";
val _ = println_colored (bold ^ bright_yellow) "   INTERPRETE SML - CONCORRENZA & SOTTOTIPAGGIO";
val _ = println_colored (bold ^ bright_cyan)   "══════════════════════════════════════════════════";
val _ = TextIO.print("\n");

use "src/Tests/ExampleTests.sml";
use "src/Tests/BasicTests.sml";
use "src/Tests/ConcurrencyTests.sml";
use "src/Tests/SubtypingTests.sml";
use "src/Tests/RecursionTests.sml";
use "src/Tests/OperatorsTests.sml";
use "src/Tests/RefTests.sml";
use "src/Tests/StoreTypeTests.sml";

val _ = TextIO.print("\n\n");
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = println_colored (bold ^ bright_green) "   TUTTI I TEST COMPLETATI CON SUCCESSO";
val _ = println_colored (bold ^ bright_green) "═══════════════════════════════════════════";
val _ = TextIO.print("\n");
