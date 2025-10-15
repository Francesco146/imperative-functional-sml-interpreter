(* Test per i tipi di riferimento generali (ref T) e l'allocazione dinamica *)

val _ = println_colored (bold ^ bright_cyan) "\n===== 🧪 TEST RIFERIMENTI DINAMICI (ref T) =====\n";

(* Test 1: Allocazione dinamica di un intero *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Allocazione dinamica - ref 42\n");
val test_ref_int = Ref (Integer 42);
val store_ref_int = [];
val _ = printreduce(test_ref_int, store_ref_int);
val _ = comparaSemantiche("Allocazione ref int", test_ref_int, store_ref_int);

(* Test 2: Allocazione e dereferenziazione *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Allocazione e dereferenziazione - let r = ref 42 in !r\n");
val test_ref_deref = Let("r", Types.Ref Types.int, 
                          Ref (Integer 42),
                          Deref(Var "r"));
val store_ref_deref = [];
val _ = printreduce(test_ref_deref, store_ref_deref);
val _ = comparaSemantiche("ref + deref", test_ref_deref, store_ref_deref);

(* Test 3: Allocazione e assegnamento *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Allocazione e assegnamento - let r = ref 10 in (r := 20; !r)\n");
val test_ref_assign = Let("r", Types.Ref Types.int,
                           Ref (Integer 10),
                           Seq(Assign(Var "r", Integer 20),
                               Deref(Var "r")));
val store_ref_assign = [];
val _ = printreduce(test_ref_assign, store_ref_assign);
val _ = comparaSemantiche("ref + assign + deref", test_ref_assign, store_ref_assign);

(* Test 4: Allocazione di un booleano *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Allocazione dinamica - ref true\n");
val test_ref_bool = Let("r", Types.Ref Types.bool,
                         Ref (Boolean true),
                         Seq(Assign(Var "r", Boolean false),
                             Deref(Var "r")));
val store_ref_bool = [];
val _ = printreduce(test_ref_bool, store_ref_bool);
val _ = comparaSemantiche("ref bool + assign", test_ref_bool, store_ref_bool);

(* Test 5: Riferimenti a record *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Riferimento a record - ref {x = 5, y = 10}\n");
val test_ref_record = Let("r", Types.Ref (Types.RecordType [("x", Types.int), ("y", Types.int)]),
                           Ref (Record([("x", Integer 5), ("y", Integer 10)])),
                           Proj("x", Deref(Var "r")));
val store_ref_record = [];
val _ = printreduce(test_ref_record, store_ref_record);
val _ = comparaSemantiche("ref record + proj", test_ref_record, store_ref_record);

(* Test 6: Funzione che restituisce un riferimento *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Funzione che alloca - (fn x:int => ref x) 100\n");
val test_ref_fn = App(Fn("x", Types.int, Ref (Var "x")), Integer 100);
val store_ref_fn = [];
val _ = printreduce(test_ref_fn, store_ref_fn);
val _ = comparaSemantiche("fn => ref", test_ref_fn, store_ref_fn);

(* Test 7: Funzione di ordine superiore con riferimenti *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("HOF con riferimenti - (fn r:ref int => (r := 99; !r)) (ref 1)\n");
val test_ref_hof = App(Fn("r", Types.Ref Types.int,
                          Seq(Assign(Var "r", Integer 99),
                              Deref(Var "r"))),
                       Ref (Integer 1));
val store_ref_hof = [];
val _ = printreduce(test_ref_hof, store_ref_hof);
val _ = comparaSemantiche("HOF ref parameter", test_ref_hof, store_ref_hof);

(* Test 8: Aliasing - due variabili che condividono lo stesso riferimento *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Aliasing - let r = ref 5 in let s = r in (s := 10; !r)\n");
val test_ref_alias = Let("r", Types.Ref Types.int,
                          Ref (Integer 5),
                          Let("s", Types.Ref Types.int,
                              Var "r",
                              Seq(Assign(Var "s", Integer 10),
                                  Deref(Var "r"))));
val store_ref_alias = [];
val _ = printreduce(test_ref_alias, store_ref_alias);
val _ = comparaSemantiche("Aliasing", test_ref_alias, store_ref_alias);

(* Test 9: Riferimento a funzione *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Riferimento a funzione - let f = ref (fn x:int => x+1) in (!f) 5\n");
val test_ref_func = Let("f", Types.Ref (Types.Arrow(Types.int, Types.int)),
                         Ref (Fn("x", Types.int, Op(Var "x", Plus, Integer 1))),
                         App(Deref(Var "f"), Integer 5));
val store_ref_func = [];
val _ = printreduce(test_ref_func, store_ref_func);
val _ = comparaSemantiche("ref to function", test_ref_func, store_ref_func);

(* Test 10: Multipli riferimenti allocati dinamicamente *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Multipli riferimenti - let r1 = ref 1 in let r2 = ref 2 in !r1 + !r2\n");
val test_multi_ref = Let("r1", Types.Ref Types.int,
                          Ref (Integer 1),
                          Let("r2", Types.Ref Types.int,
                              Ref (Integer 2),
                              Op(Deref(Var "r1"), Plus, Deref(Var "r2"))));
val store_multi_ref = [];
val _ = printreduce(test_multi_ref, store_multi_ref);
val _ = comparaSemantiche("Multiple refs", test_multi_ref, store_multi_ref);

(* Test 11: Riferimenti annidati (ref (ref T)) *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Riferimenti annidati - let r = ref (ref 42) in !(!r)\n");
val test_nested_ref = Let("r", Types.Ref (Types.Ref Types.int),
                           Ref (Ref (Integer 42)),
                           Deref(Deref(Var "r")));
val store_nested_ref = [];
val _ = printreduce(test_nested_ref, store_nested_ref);
val _ = comparaSemantiche("Nested refs", test_nested_ref, store_nested_ref);

(* Test 12: Riferimento aggiornato con un altro riferimento *)
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Riferimento a riferimento - let r1 = ref 10 in let r2 = ref r1 in (!r2) := 20; !(!r2)\n");
val test_ref_to_ref = Let("r1", Types.Ref Types.int,
                           Ref (Integer 10),
                           Let("r2", Types.Ref (Types.Ref Types.int),
                               Ref (Var "r1"),
                               Seq(Assign(Deref(Var "r2"), Integer 20),
                                   Deref(Deref(Var "r2")))));
val store_ref_to_ref = [];
val _ = printreduce(test_ref_to_ref, store_ref_to_ref);
val _ = comparaSemantiche("Ref to ref with assign", test_ref_to_ref, store_ref_to_ref);

val _ = TextIO.print("\n");
