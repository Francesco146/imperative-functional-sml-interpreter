(* Tests per operatori: divisione per zero, not booleana, uguaglianza strutturale *)

val _ = println_colored (bold ^ bright_magenta) "\n===== 🧪 TEST OPERATORI =====\n";

(* Divisione per zero: deve sollevare Fail a runtime nel valutatore *)
(* 1 / 0 *)
val test_div_zero = Op(Integer 1, Div, Integer 0);
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Divisione per zero\n");
val _ = (printreduce(test_div_zero, []) handle Fail s => println_colored bright_red ("Catturato errore di runtime atteso: " ^ s));
val _ = (comparaSemantiche("Divisione per zero", test_div_zero, [])) handle Fail s => println_colored bright_red ("Catturato errore di runtime atteso in comparaSemantiche: " ^ s);

(* Not booleano: not true => false *)
(* not true *)
val test_not = Not (Boolean true);
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Not booleano\n");
val _ = printreduce(test_not, []);
val _ = comparaSemantiche("Not booleano", test_not, []);

(* Eq/NEQ su booleani *)
(* true = false *)
val test_eq_bool = Op(Boolean true, Eq, Boolean false);
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Eq su booleani\n");
val _ = printreduce(test_eq_bool, []);
val _ = comparaSemantiche("Eq su booleani", test_eq_bool, []);

(* Eq su record: {a = 1, b = true} = {a = 1, b = true} *)
(* {a = 1, b = true} = {a = 1, b = true} *)
val r1 = Record([("a", Integer 1), ("b", Boolean true)]);
val r2 = Record([("a", Integer 1), ("b", Boolean true)]);
val test_eq_record = Op(r1, Eq, r2);
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Eq su record\n");
val _ = printreduce(test_eq_record, []);
val _ = comparaSemantiche("Eq su record", test_eq_record, []);

(* NEQ su record differenti *)
(* {a = 1, b = true} <> {a = 2, b = false} *)
val r3 = Record([("a", Integer 2), ("b", Boolean false)]);
val test_neq_record = Op(r1, NEQ, r3);
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("NEQ su record differenti\n");
val _ = printreduce(test_neq_record, []);
val _ = comparaSemantiche("NEQ su record differenti", test_neq_record, []);

(* EQ su record con campi in ordine diverso *)
(* {a = 1, b = true} = {b = true, a = 1} *)
val r4 = Record([("b", Boolean true), ("a", Integer 1)]);
val test_eq_record_diff_order = Op(r1, Eq, r4);
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("EQ su record con campi in ordine diverso\n");
val _ = printreduce(test_eq_record_diff_order, []);
val _ = comparaSemantiche("EQ su record con campi in ordine diverso", test_eq_record_diff_order, []);

(* TODO: In realtà vogliamo implementare l'assegnamento anche per i booleani e i record, ma per ora lasciamo solo gli interi per semplicità *)
(* Assegnamento non intero: deve sollevare Fail a runtime nel valutatore *)
(* x := true and false *)
val test_assign_non_int = Assign("x", Op(Boolean true, And, Boolean false));
val _ = print_colored bright_yellow "\n⚡ Test: ";
val _ = TextIO.print("Assegnamento non intero\n");
val _ = (printreduce(test_assign_non_int, []) handle Fail s => println_colored bright_red ("Catturato errore di runtime atteso: " ^ s));
val _ = (comparaSemantiche("Assegnamento non intero", test_assign_non_int, [])) handle Fail s => println_colored bright_red ("Catturato errore di runtime atteso in comparaSemantiche: " ^ s);
