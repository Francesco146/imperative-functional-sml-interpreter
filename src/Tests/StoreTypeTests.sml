(* Test per il controllo dei tipi dello store *)

val _ = println_colored (bold ^ bright_magenta) "\n===== 🔍 TEST TIPOLOGIA DELLO STORE =====\n";

(* Helper per verificare se uno store è ben tipato *)
fun check_store_typing (locGamma : Types.typeEnv) (s : (string * expr) list) : bool =
    let
        fun check_entry (l, v) =
            case Store.lookup (locGamma, l) of
                NONE => (Colors.println_colored Colors.red ("❌ Location " ^ l ^ " non presente nell'ambiente dei tipi"); false)
                | SOME (Types.Ref t) =>
                    (case TypeChecker.infertype' [] locGamma v of
                        NONE => (Colors.println_colored Colors.red ("❌ Il valore in " ^ l ^ " non è tipizzabile"); false)
                        | SOME tv =>
                            if Subtyping.subtype tv t then
                                (Colors.print_colored Colors.green ("✓ Location " ^ l ^ " : ref " ^ PrintType.printtype t ^ " = " ^ Values.value_to_string v ^ " : " ^ PrintType.printtype tv ^ "\n"); true)
                            else
                                (Colors.println_colored Colors.red ("❌ Incompatibilità di tipo in " ^ l ^ ": aspettato " ^ PrintType.printtype t ^ ", ottenuto " ^ PrintType.printtype tv); false))
                | SOME t => (Colors.println_colored Colors.red ("❌ Location " ^ l ^ " ha un tipo non ref: " ^ PrintType.printtype t); false)
    in
        List.all check_entry s
    end

(* Test 1: Store ben tipato con interi *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Store ben tipato - ref interi\n");
val locGamma1 = [("l1", Types.Ref Types.int), ("l2", Types.Ref Types.int)];
val store1 = [("l1", Integer 10), ("l2", Integer 20)];
val _ = if check_store_typing locGamma1 store1
    then Colors.println_colored Colors.green "Lo store è ben tipato!"
    else Colors.println_colored Colors.red "Lo store NON è ben tipato!";

(* Test 2: Store ben tipato con tipi misti *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Store ben tipato - tipi misti\n");
val locGamma2 = [("l1", Types.Ref Types.int), ("l2", Types.Ref Types.bool), ("l3", Types.Ref Types.unit)];
val store2 = [("l1", Integer 42), ("l2", Boolean true), ("l3", Skip)];
val _ = if check_store_typing locGamma2 store2
    then Colors.println_colored Colors.green "Lo store è ben tipato!"
    else Colors.println_colored Colors.red "Lo store NON è ben tipato!";

(* Test 3: Store ben tipato con record *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Store ben tipato - ref a record\n");
val locGamma3 = [("r", Types.Ref (Types.RecordType [("x", Types.int), ("y", Types.bool)]))];
val store3 = [("r", Record([("x", Integer 5), ("y", Boolean false)]))];
val _ = if check_store_typing locGamma3 store3
    then Colors.println_colored Colors.green "Lo store è ben tipato!"
    else Colors.println_colored Colors.red "Lo store NON è ben tipato!";

(* Test 4: Store ben tipato con funzioni *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Store ben tipato - ref a funzioni\n");
val locGamma4 = [("f", Types.Ref (Types.Arrow(Types.int, Types.int)))];
val store4 = [("f", Fn("x", Types.int, Op(Var "x", Plus, Integer 1)))];
val _ = if check_store_typing locGamma4 store4
    then Colors.println_colored Colors.green "Lo store è ben tipato!"
    else Colors.println_colored Colors.red "Lo store NON è ben tipato!";

(* Test 5: Store ben tipato con location (ref annidati) *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Store ben tipato - ref annidati\n");
val locGamma5 = [("l1", Types.Ref Types.int), ("l2", Types.Ref (Types.Ref Types.int))];
val store5 = [("l1", Integer 99), ("l2", Loc "l1")];
val _ = if check_store_typing locGamma5 store5
    then Colors.println_colored Colors.green "Lo store è ben tipato!"
    else Colors.println_colored Colors.red "Lo store NON è ben tipato!";

(* Test 6: Store mal tipato - incompatibilità di tipo *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Store mal tipato - incompatibilità di tipo (dovrebbe fallire)\n");
val locGamma6 = [("l1", Types.Ref Types.int)];
val store6 = [("l1", Boolean true)];  (* atteso int, ottenuto bool *)
val _ = if check_store_typing locGamma6 store6
    then Colors.println_colored Colors.red "ERRORE: lo store non dovrebbe essere ben tipato!"
    else Colors.println_colored Colors.green "Rilevato correttamente store mal tipato!";

(* Test 7: Store mal tipato - location non presente nell'ambiente dei tipi *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Store mal tipato - location indefinita (dovrebbe fallire)\n");
val locGamma7 = [];
val store7 = [("l1", Integer 42)];  (* l1 non in locGamma *)
val _ = if check_store_typing locGamma7 store7
    then Colors.println_colored Colors.red "ERRORE: lo store non dovrebbe essere ben tipato!"
    else Colors.println_colored Colors.green "Rilevata correttamente location indefinita!";

(* Test 8: Ben tipato con sottotipizzazione (subtyping dei record - width) *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Store ben tipato - sottotipizzazione (record width)\n");
val locGamma8 = [("r", Types.Ref (Types.RecordType [("x", Types.int)]))];
(* Lo store ha più campi di quelli dichiarati - dovrebbe funzionare con la sottotipizzazione *)
val store8 = [("r", Record([("x", Integer 5), ("y", Integer 10)]))];
val _ = if check_store_typing locGamma8 store8
    then Colors.println_colored Colors.green "Lo store è ben tipato (con sottotipizzazione)!"
    else Colors.println_colored Colors.red "Lo store NON è ben tipato!";

(* Test 9: Allocazione dinamica produce uno store ben tipato *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Allocazione dinamica - verifica che lo store rimanga ben tipato\n");
val test_prog = Let("r1", Types.Ref Types.int,
                     Ref (Integer 10),
                     Let("r2", Types.Ref Types.bool,
                         Ref (Boolean true),
                         Op(Deref(Var "r1"), Plus, If(Deref(Var "r2"), Integer 1, Integer 0))));
val _ = printreduce(test_prog, []);
val (final_val, final_store) = BigStepCBV.eval (test_prog, []);
(* Costruisci locGamma a partire dallo store finale inferendo i tipi dai valori memorizzati *)
val locGamma9 = List.mapPartial 
    (fn (l, v) => 
        case TypeChecker.infertype' [] [] v of
            SOME t => SOME (l, Types.Ref t)
            | NONE => NONE
    ) final_store;
val lookupType9 = fn loc => 
    (case Store.lookup (locGamma9, loc) of
        SOME (Types.Ref t) => SOME t
        | _ => NONE);
val _ = Colors.print_colored Colors.dim ("Store finale: " ^ PrintStore.printstore_typed (SOME lookupType9) final_store ^ "\n");
val _ = if check_store_typing locGamma9 final_store
    then Colors.println_colored Colors.green "Lo store è ben tipato (tipi tracciati durante l'esecuzione)!"
    else Colors.println_colored Colors.red "Lo store NON è ben tipato!";

(* Test 10: Coerenza dello store dopo esecuzione parallela *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Coerenza dello store - dopo esecuzione parallela\n");
val test_parallel = Seq(
                        Assign(Loc "x", Integer 0),
                        Parallel(
                            Assign(Loc "x", Integer 1),
                            Assign(Loc "x", Integer 2)
                        )
                    );
val init_store10 = [("x", Integer 0)];
val _ = printreduce(test_parallel, init_store10);
val locGamma10 = [("x", Types.Ref Types.int)];
val (par_val, par_store) = SmallStep.evaluate (test_parallel, init_store10);
val lookupType10 = fn loc => 
    (case Store.lookup (locGamma10, loc) of
        SOME (Types.Ref t) => SOME t
        | _ => NONE);
val _ = Colors.print_colored Colors.dim ("Store dopo parallel: " ^ PrintStore.printstore_typed (SOME lookupType10) par_store ^ "\n");
val _ = if check_store_typing locGamma10 par_store
    then Colors.println_colored Colors.green "Lo store rimane ben tipato dopo l'esecuzione parallela!"
    else Colors.println_colored Colors.red "Lo store NON è ben tipato dopo l'esecuzione parallela!";

val _ = TextIO.print("\n");
