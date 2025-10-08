(* Test di sottotipaggio per record e funzioni *)

val _ = println_colored (bold ^ bright_green) "\n===== 📐 TEST SOTTOTIPAGGIO =====\n";

(* Test con record e proiezione *)
(* 
let r : {flag:bool, n:int} = {flag=true, n=5} in
    (fn rec : {flag:bool, n:int} => if #flag rec then #n rec + 1 else 0) r 
*)
val recordProg =
    Syntax.Let("r", RecordType [("flag", bool), ("n", int)],
        Syntax.Record([("flag", Syntax.Boolean true), ("n", Syntax.Integer 5)]),
        Syntax.App(
            Syntax.Fn("rec", RecordType [("flag", bool), ("n", int)],
                Syntax.If(Syntax.Proj("flag", Syntax.Var "rec"), Syntax.Op(Syntax.Proj("n", Syntax.Var "rec"), Syntax.Plus, Syntax.Integer 1), Syntax.Integer 0)
            ),
            Syntax.Var "r"
        )
    );

val store_recordProg = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Programma con record e proiezione\n");
val _ = printreduce(recordProg, store_recordProg);
val _ = comparaSemantiche("Programma con record e proiezione", recordProg, store_recordProg);

(* let r : {a:int,b:int} = {a=5,b=10} in #a (cast r) *)
val castTest = Syntax.Let("r", RecordType [("a", int), ("b", int)],
                    Syntax.Record([("a", Syntax.Integer 5), ("b", Syntax.Integer 10)]),
                    Syntax.Proj("a", Syntax.Cast(RecordType [("a", int)], Syntax.Var "r"))
                );
val store_castTest = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Downcast Record\n");
val _ = printreduce(castTest, store_castTest);
val _ = comparaSemantiche("Downcast Record", castTest, store_castTest);

(* Usa f con tipo {p:int} -> {a:int}    (covarianza sul risultato) *)
(* let f : {p:int} -> {a:int,b:int} = fn x : {p:int} => {a=#p x, b=28} in ( f {p=7} ) *)
val fDef = Syntax.Let("f", Arrow(RecordType [("p", int)], RecordType [("a", int),("b", int)]),
                Syntax.Fn("x", RecordType [("p", int)], Syntax.Record([("a", Syntax.Proj("p", Syntax.Var "x")), ("b", Syntax.Integer 28)])),
                Syntax.App(Syntax.Var "f", Syntax.Record([("p", Syntax.Integer 7)]))
            );
val store_fDef = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Sottotipaggio su Funzione (risultato covariante)\n");
val _ = printreduce(fDef, store_fDef);
val _ = comparaSemantiche("Sottotipaggio su Funzione (risultato covariante)", fDef, store_fDef);

(* Esempio: controvarianza di funzione sull'argomento - accetta una funzione che richiede un argomento di supertipo dove è necessario un sottotipo *)
(* l'uso di g di tipo {p:int} -> {a:int}  NON dovrebbe essere consentito (la controvarianza degli argomenti lo impedisce).
Mostreremo invece un caso di controvarianza valido: un consumatore che si aspetta {p:int} -> {a:int} può accettare una funzione il cui parametro è un supertipo di {p:int}
*)
(* let g : {p:int,q:int} -> {a:int} = fn x:{p:int,q:int} => {a=#p x} in ( g {p=9,q=1} ) *)
val gProg = Syntax.Let("g", Arrow(RecordType [("p", int),("q", int)], RecordType [("a", int)]),
                Syntax.Fn("x", RecordType [("p", int),("q", int)], Syntax.Record([("a", Syntax.Proj("p", Syntax.Var "x"))])),
                     (* Tentiamo di usare g in un contesto che richiede una funzione di tipo {p:int} -> {a:int}.
                         Ricordare la regola sulle frecce: Arrow(A1,R1) <: Arrow(A2,R2) se A2 <: A1 (controvarianza
                         sugli argomenti) e R1 <: R2 (covarianza sui risultati). Qui mostriamo sia il caso diretto
                         di applicazione sia il caso in cui è necessario un cast per adattare una funzione il cui
                         parametro ha un tipo "più grande" (più ricco) al tipo richiesto "più piccolo" (più specifico).
                     *)
                Syntax.App(Syntax.Var "g", Syntax.Record([("p", Syntax.Integer 9), ("q", Syntax.Integer 1)]))
            );
val store_gProg = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Controvarianza su Funzione (applicazione)\n");
val _ = printreduce(gProg, store_gProg);
val _ = comparaSemantiche("Controvarianza su Funzione (applicazione)", gProg, store_gProg);

(* let g : {p:int} -> {a:int} = fn x:{p:int} => {a=#p x} in ( g {p=9,q=1} ) *)
val validContravariantUse = Syntax.Let("g", Arrow(RecordType [("p", int)], RecordType [("a", int)]),
                Syntax.Fn("x", RecordType [("p", int)], Syntax.Record([("a", Syntax.Proj("p", Syntax.Var "x"))])),
                Syntax.App(Syntax.Cast(Arrow(RecordType [("p", int)], RecordType [("a", int)]), Syntax.Var "g"), Syntax.Record([("p", Syntax.Integer 9), ("q", Syntax.Integer 1)]))
            );
val store_validContravariantUse = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Controvarianza su Funzione (uso valido)\n");
val _ = printreduce(validContravariantUse, store_validContravariantUse);
val _ = comparaSemantiche("Controvarianza su Funzione (uso valido)", validContravariantUse, store_validContravariantUse);

(* 
let hof : ( {p:int} -> {a:int} ) -> int = fn h => (h {p=3}).a + 1 in
    let bigfun : {p:int,q:int} -> {a:int,b:int} = fn x => {a=#p x, b=0} in
        hof (cast bigfun)
    end
end
*)
val hofProg = Syntax.Let("hof", Arrow(Arrow(RecordType [("p", int)], RecordType [("a", int)]), int),
                Syntax.Fn("h", Arrow(RecordType [("p", int)], RecordType [("a", int)]),
                    Syntax.Op(Syntax.Proj("a", Syntax.App(Syntax.Var "h", Syntax.Record([("p", Syntax.Integer 3)]))), Syntax.Plus, Syntax.Integer 1)
                ),
                Syntax.Let("bigfun", Arrow(RecordType [("p", int),("q", int)], RecordType [("a", int),("b", int)]),
                    Syntax.Fn("x", RecordType [("p", int),("q", int)], Syntax.Record([("a", Syntax.Proj("p", Syntax.Var "x")), ("b", Syntax.Integer 0)])),
                    Syntax.App(Syntax.Var "hof", Syntax.Cast(Arrow(RecordType [("p", int)], RecordType [("a", int)]), Syntax.Var "bigfun"))
                )
            );
val store_hofProg = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Sottotipaggio di Funzioni di Ordine Superiore (dovrebbe fallire)\n");
val _ = printreduce(hofProg, store_hofProg);
val _ = comparaSemantiche("Sottotipaggio di Funzioni di Ordine Superiore (dovrebbe fallire)", hofProg, store_hofProg);

(* Test di cast negativo a runtime: prova a convertire {a:int} in {a:int,b:int} 
(dovrebbe fallire in fase di esecuzione) *)
(* let r : {a:int} = {a=1} in #b (cast r) *)
val badCast = Syntax.Let("r", RecordType [("a", int)], Syntax.Record([("a", Syntax.Integer 1)]),
                  Syntax.Proj("b", Syntax.Cast(RecordType [("a", int),("b", int)], Syntax.Var "r"))
                );
val store_badCast = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Cattivo Downcast (dovrebbe fallire)\n");
val _ = (printreduce(badCast, store_badCast));
val _ = comparaSemantiche("Cattivo Downcast (dovrebbe fallire)", badCast, store_badCast);

(* 1) Let vs LetCBN: con call-by-value il valore viene valutato e poi sostituito;
    con call-by-name l'espressione viene sostituita direttamente.
    Qui mostriamo un esempio con record che ha campi extra: in CBN la
    sostituzione mantiene il record intero (poi proiezioni funzionano),
    mentre in CBV possiamo fare un cast prima di passarlo se necessario.
*)
val testLetCBN = Syntax.LetCBN("g", Arrow(RecordType [("p", int)], RecordType [("a", int)]),
              Syntax.Fn("x", RecordType [("p", int)], Syntax.Record([("a", Syntax.Proj("p", Syntax.Var "x"))])),
              Syntax.AppCBN(Syntax.Var "g", Syntax.Record([("p", Syntax.Integer 9), ("q", Syntax.Integer 1)]))
            );
val store_testLetCBN = [];
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("LetCBN/AppCBN (esempio controvarianza)\n");
val _ = printreduce(testLetCBN, store_testLetCBN);
val _ = comparaSemanticheCBN("Controvarianza CBN esempio", testLetCBN, store_testLetCBN);

(* 2) Confronto esplicito tra CBV e CBN su un esempio semplice di sostituzione non valutata *)
val cbv_vs_cbn_let = Syntax.Let("y", RecordType [("a", int)], Syntax.Record([("a", Syntax.Integer 1), ("b", Syntax.Integer 2)]), Syntax.Proj("a", Syntax.Var "y"));
val cbn_vs_cbv_letcbn = Syntax.LetCBN("y", RecordType [("a", int)], Syntax.Record([("a", Syntax.Integer 1), ("b", Syntax.Integer 2)]), Syntax.Proj("a", Syntax.Var "y"));
val _ = print_colored bright_magenta "\n📊 Test: "; 
val _ = TextIO.print("Confronto CBV vs CBN su let/letcbn\n");
val _ = printreduce(cbv_vs_cbn_let, []);
val _ = printreduce(cbn_vs_cbv_letcbn, []);
val _ = comparaSemantiche("CBV let vs CBN letcbn (esempio semplice)", cbv_vs_cbn_let, []);
val _ = comparaSemanticheCBN("CBV vs CBN (letcbn) confronto", cbn_vs_cbv_letcbn, []);
