val _ = println_colored (bold ^ bright_green) "\n===== 📐 TEST SOTTOTIPAGGIO =====\n";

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

val store_recordProg = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Programma con record e proiezione\n");
val _ = printreduce(recordProg, store_recordProg);
val _ = comparaSemantiche("Programma con record e proiezione", recordProg, store_recordProg);

val castTest = Let("r", RecordType [("a", int), ("b", int)],
                    Record([("a", Integer 5), ("b", Integer 10)]),
                    Proj("a", Cast(RecordType [("a", int)], Var "r"))
                );
val store_castTest = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Downcast Record\n");
val _ = printreduce(castTest, store_castTest);
val _ = comparaSemantiche("Downcast Record", castTest, store_castTest);

val fDef = Let("f", Arrow(RecordType [("p", int)], RecordType [("a", int),("b", int)]),
                Fn("x", RecordType [("p", int)], Record([("a", Proj("p", Var "x")), ("b", Integer 28)])),
                App(Var "f", Record([("p", Integer 7)]))
            );
val store_fDef = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Sottotipaggio su Funzione (risultato covariante)\n");
val _ = printreduce(fDef, store_fDef);
val _ = comparaSemantiche("Sottotipaggio su Funzione (risultato covariante)", fDef, store_fDef);

val gProg = Let("g", Arrow(RecordType [("p", int),("q", int)], RecordType [("a", int)]),
                Fn("x", RecordType [("p", int),("q", int)], Record([("a", Proj("p", Var "x"))])),
                     
                App(Var "g", Record([("p", Integer 9), ("q", Integer 1)]))
            );
val store_gProg = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Controvarianza su Funzione (applicazione)\n");
val _ = printreduce(gProg, store_gProg);
val _ = comparaSemantiche("Controvarianza su Funzione (applicazione)", gProg, store_gProg);

val validContravariantUse = Let("g", Arrow(RecordType [("p", int)], RecordType [("a", int)]),
                Fn("x", RecordType [("p", int)], Record([("a", Proj("p", Var "x"))])),
                App(Cast(Arrow(RecordType [("p", int)], RecordType [("a", int)]), Var "g"), Record([("p", Integer 9), ("q", Integer 1)]))
            );
val store_validContravariantUse = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Controvarianza su Funzione (uso valido)\n");
val _ = printreduce(validContravariantUse, store_validContravariantUse);
val _ = comparaSemantiche("Controvarianza su Funzione (uso valido)", validContravariantUse, store_validContravariantUse);

val hofProg = Let("hof", Arrow(Arrow(RecordType [("p", int)], RecordType [("a", int)]), int),
                Fn("h", Arrow(RecordType [("p", int)], RecordType [("a", int)]),
                    Op(Proj("a", App(Var "h", Record([("p", Integer 3)]))), Plus, Integer 1)
                ),
                Let("bigfun", Arrow(RecordType [("p", int),("q", int)], RecordType [("a", int),("b", int)]),
                    Fn("x", RecordType [("p", int),("q", int)], Record([("a", Proj("p", Var "x")), ("b", Integer 0)])),
                    App(Var "hof", Cast(Arrow(RecordType [("p", int)], RecordType [("a", int)]), Var "bigfun"))
                )
            );
val store_hofProg = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Sottotipaggio di Funzioni di Ordine Superiore (dovrebbe fallire)\n");
val _ = printreduce(hofProg, store_hofProg);
val _ = comparaSemantiche("Sottotipaggio di Funzioni di Ordine Superiore (dovrebbe fallire)", hofProg, store_hofProg);

val badCast = Let("r", RecordType [("a", int)], Record([("a", Integer 1)]),
                  Proj("b", Cast(RecordType [("a", int),("b", int)], Var "r"))
                );
val store_badCast = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Cattivo Downcast (dovrebbe fallire)\n");
val _ = (printreduce(badCast, store_badCast));
val _ = comparaSemantiche("Cattivo Downcast (dovrebbe fallire)", badCast, store_badCast);

val testLetCBN = LetCBN("g", Arrow(RecordType [("p", int)], RecordType [("a", int)]),
              Fn("x", RecordType [("p", int)], Record([("a", Proj("p", Var "x"))])),
              AppCBN(Var "g", Record([("p", Integer 9), ("q", Integer 1)]))
            );
val store_testLetCBN = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("LetCBN/AppCBN (esempio controvarianza)\n");
val _ = printreduce(testLetCBN, store_testLetCBN);
val _ = comparaSemanticheCBN("Controvarianza CBN esempio", testLetCBN, store_testLetCBN);

val cbv_vs_cbn_let = Let("y", RecordType [("a", int)], Record([("a", Integer 1), ("b", Integer 2)]), Proj("a", Var "y"));
val cbn_vs_cbv_letcbn = LetCBN("y", RecordType [("a", int)], Record([("a", Integer 1), ("b", Integer 2)]), Proj("a", Var "y"));
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Confronto CBV vs CBN su let/letcbn\n");
val _ = printreduce(cbv_vs_cbn_let, []);
val _ = printreduce(cbn_vs_cbv_letcbn, []);
val _ = comparaSemantiche("CBV let vs CBN letcbn (esempio semplice)", cbv_vs_cbn_let, []);
val _ = comparaSemanticheCBN("CBV vs CBN (letcbn) confronto", cbn_vs_cbv_letcbn, []);
