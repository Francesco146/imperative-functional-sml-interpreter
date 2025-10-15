(* =============================================================================
 * Scopo: Semantica Operazionale Big-Step Call-by-Name (Lazy Evaluation)
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo implementa la semantica operazionale big-step con strategia
 * call-by-name (lazy evaluation). Sostituisce espressioni SENZA valutarle,
 * ritardando la valutazione fino a quando il valore è effettivamente necessario.
 * 
 * ===== CARATTERISTICHE ARCHITETTURALI =====
 *
 * 1. Valutazione Lazy (Call-by-Name):
 *    - Argomenti NON valutati prima dell'applicazione
 *    - Sostituzione testuale diretta delle espressioni
 *    - Valutazione solo quando necessario
 *    - Possibile ricalcolo multiplo dello stesso argomento
 *
 * 2. Sostituzione Diretta:
 *    - App (fn x => body) arg  ⇓  [arg/x]body (poi valuta)
 *    - LetCBN x = e1 in e2     ⇓  [e1/x]e2 (poi valuta)
 *    - Nessuna pre-valutazione di e1 o arg
 *
 * 3. Vantaggi Call-by-Name:
 *    - Può terminare quando CBV divergerebbe
 *    - Argomenti non usati non vengono mai valutati
 *    - Supporta naturally infinite data structures (se implementate)
 *
 * 4. Svantaggi Call-by-Name:
 *    - Possibile ricalcolo multiplo dello stesso argomento
 *    - Difficile ragionare su effetti collaterali
 *    - Potenzialmente meno efficiente senza memoization
 *
 * ===== DIFFERENZE SEMANTICHE =====
 *
 * vs BigStepCBV:
 *   - CBN: sostituisce SENZA valutare (lazy)
 *   - CBV: valuta PRIMA di sostituire (eager)
 *   
 *   Esempio divergenza:
 *     (fn x => 5) (while true do skip)
 *     - CBN: termina con 5 (argomento mai valutato)
 *     - CBV: diverge (valuta argomento infinito)
 *
 * vs SmallStep:
 *   - Big-step CBN: NO stati intermedi
 *   - Small-step: mostra ogni passo di riduzione
 *
 * ===== GIUDIZI DI VALUTAZIONE =====
 *
 * Forma: (e, σ) ⇓_CBN (v, σ')
 * Leggi: "L'espressione e con store σ valuta (CBN) a valore v con store σ'"
 *
 * Regola Caratteristica (Applicazione CBN):
 *   (e1, σ) ⇓ (fn x:T.body, σ1)
 *   ([e2/x]body, σ1) ⇓ (v, σ2)
 *   ----------------------------------------
 *   (e1 e2, σ) ⇓ (v, σ2)
 *
 * Nota: e2 NON viene valutato prima della sostituzione
 * ============================================================================= *)

structure BigStepCBN = struct
    
    (* =========================================================================
     * FUNZIONE DI VALUTAZIONE PRINCIPALE
     * ========================================================================= *)
    
    (* Valutatore big-step call-by-name
     * 
     * Scopo: Valutare espressioni con semantica lazy (call-by-name)
     * 
     * Tipo: expr * store -> expr * store
     * 
     * Parametri:
     *   - (exp, s): Espressione da valutare e store iniziale
     * Restituisce: (valore, store finale)
     * Solleva: Fail se errore runtime
     * 
     * Comportamento Lazy:
     *   - Applicazione: sostituisce argomento NON valutato
     *   - Let: sostituisce espressione binding NON valutata
     *   - Fixpoint: espansione lazy con sostituzione diretta
     * 
     * Differenza Chiave vs CBV:
     *   eval'_cbn NON valuta argomenti prima di sostituirli nel corpo.
     *   La valutazione avviene solo quando il valore è necessario.
     *)
    val eval_cbn =
        let fun eval'_cbn (depth, exp, s) = 
            let val _ = DivergenceGuard.check_iteration_limit (depth, "BigStepCBN", DivergenceGuard.get_bigstep_cbn_max (), exp)
            in case exp of
                (* Riduzione Integer (valore intero)
                 *
                 * Scopo: Riconoscere i numeri interi come valori finali nella semantica
                 * lazy. Restituisce il valore stesso e lo store invariato.
                 *)
                Syntax.Integer n => (Syntax.Integer n, s)

                (* Riduzione Boolean (valore booleano)
                 *
                 * Scopo: Trattare i booleani true/false come valori in forma normale.
                 * Restituisce il valore e lo store invariato.
                 *)
                | Syntax.Boolean b => (Syntax.Boolean b, s)

                (* Riduzione Loc (valore locazione)
                 *
                 * Scopo: Trattare le locazioni come valori.
                 * Restituisce la locazione e lo store invariato.
                 *)
                | Syntax.Loc l => (Syntax.Loc l, s)

                (* Riduzione Skip (comando vuoto)
                 *
                 * Scopo: Indicare il completamento di un comando imperativo.
                 * Restituisce Skip e lo store invariato.
                 *)
                | Syntax.Skip => (Syntax.Skip, s)

                (* Riduzione Not (negazione)
                 *
                 * Scopo: Valutare l'argomento e applicare la negazione booleana.
                 * Comportamento: valuta e e applica Operators.apply_not sul risultato.
                 *)
                | Syntax.Not e =>
                    let
                        val (v, s1) = eval'_cbn (depth-1, e, s)
                    in
                        (Operators.apply_not v, s1)
                    end

                (* Riduzione Op (operatori binari)
                 *
                 * Scopo: Valutare gli operandi left-to-right (in questo implementazione)
                 * e applicare l'operatore sui valori risultanti.
                 *)
                | Syntax.Op (e1, opr, e2) =>
                    let
                        val (v1, s1) = eval'_cbn (depth-1, e1, s)
                        val (v2, s2) = eval'_cbn (depth-1, e2, s1)
                    in
                        (Operators.apply_operator (v1, opr, v2), s2)
                    end
                (* Riduzione If (condizionale)
                 *
                 * Scopo: Valutare la guardia e scegliere il ramo corrispondente.
                 * Comportamento: come in CBV, la guardia viene valutata; qui la
                 * semantica complessiva è CBN per gli argomenti e le sostituzioni.
                 *)
                | Syntax.If (e1, e2, e3) =>
                    let val (v1, s1) = eval'_cbn (depth-1, e1, s)
                    in case v1 of
                        Syntax.Boolean true => eval'_cbn (depth-1, e2, s1)
                        | Syntax.Boolean false => eval'_cbn (depth-1, e3, s1)
                        | _ => raise Fail ("La condizione dell'if deve essere booleana, valore: " ^ PrintExpr.printexp v1)
                    end
                (* Riduzione Deref (lettura store)
                 *
                 * Scopo: Ottenere il valore memorizzato in una locazione.
                 * Solleva Fail se la locazione non esiste.
                 *)
                | Syntax.Deref e =>
                    let val (ve, s1) = eval'_cbn (depth-1, e, s)
                    in case ve of
                        Syntax.Loc l => (case Store.lookup (s1, l) of SOME v => (v, s1) | NONE => raise Fail ("Locazione non definita: " ^ l))
                        | _ => raise Fail ("Dereferenziazione su valore non-loc: " ^ PrintExpr.printexp ve)
                    end

                (* Riduzione Assign (assegnamento)
                 *
                 * Scopo: Valutare l'espressione e aggiornare lo store con il valore
                 * se è un intero. Restituisce Skip e lo store aggiornato.
                 *)
                | Syntax.Assign (e1, e2) =>
                    let val (lv, s1) = eval'_cbn (depth-1, e1, s)
                    in case lv of
                        Syntax.Loc l => (let val (v, s2) = eval'_cbn (depth-1, e2, s1) in case Store.update (s2, (l, v)) of SOME s' => (Syntax.Skip, s') | NONE => raise Fail ("Impossibile aggiornare la locazione: " ^ l) end)
                        | _ => raise Fail ("Assegnamento su non-loc: " ^ PrintExpr.printexp lv)
                    end
                (* Riduzione Seq (sequenza)
                 *
                 * Scopo: Eseguire e1 poi e2, threading lo store.
                 *)
                | Syntax.Seq (e1, e2) => let val (_, s1) = eval'_cbn (depth-1, e1, s) in eval'_cbn (depth-1, e2, s1) end

                (* Riduzione While (ciclo)
                 *
                 * Scopo: Valutare la condizione e, se true, eseguire il corpo e ricorrere.
                 *)
                | Syntax.While (e1, e2) => let val (v1, s1) = eval'_cbn (depth-1, e1, s) in case v1 of Syntax.Boolean true => let val (_, s2) = eval'_cbn (depth-1, e2, s1) in eval'_cbn (depth-1, Syntax.While(e1,e2), s2) end | Syntax.Boolean false => (Syntax.Skip, s1) | _ => raise Fail "La condizione del while deve essere booleana" end

                (* Riduzione Choice (scelta casuale)
                 *
                 * Scopo: Scegliere un ramo in modo pseudo-casuale e valutarlo.
                 *)
                | Syntax.Choice (e1, e2) => if RandomUtil.rand() < 0.5 then eval'_cbn (depth-1, e1, s) else eval'_cbn (depth-1, e2, s)

                (* Riduzione Parallel (approssimazione sequenziale della concorrenza)
                 *
                 * Scopo: Fornire una semantica deterministica che rappresenta
                 * una possibile schedulazione (qui prima e1 poi e2).
                 *)
                | Syntax.Parallel (e1, e2) => let val (_, s1) = eval'_cbn (depth-1, e1, s) val (_, s2) = eval'_cbn (depth-1, e2, s1) in (Syntax.Skip, s2) end

                (* Riduzione Await (delegata)
                 *
                 * Scopo: Delegare la logica atomica di await a SharedEvaluationCore
                 * passando il valutatore locale per preservare lo store.
                 *)
                | Syntax.Await (e1, e2) => 
                    (* Wrapper per eval'_cbn che nasconde il parametro depth *)
                    let fun eval_wrapper (e, st) = eval'_cbn (depth-1, e, st)
                    in SharedEvaluationCore.eval_await (e1, e2, s, eval_wrapper) end

                (* Riduzione Var (variabile libera)
                 *
                 * Scopo: Segnalare errori su variabili libere; il valutatore assume
                 * termini chiusi (closed terms).
                 *)
                | Syntax.Var x => raise Fail ("Variabile non definita: " ^ x)
                
                (* Funzioni: già valori *)
                (* Riduzione Fn (funzione/lambda)
                 *
                 * Scopo: Considerare le funzioni come valori (closure sintattiche).
                 * Comportamento: Restituisce la funzione stessa e lo store invariato.
                 *)
                | Syntax.Fn (x, t, e) => (Syntax.Fn (x, t, e), s)
                
                (* Applicazione funzione (Call-by-Name) - DIFFERENZA CHIAVE vs CBV
                 * 
                 * Regola CBN:
                 *   (e1, σ) ⇓ (fn x:T.body, σ1)
                 *   ([e2/x]body, σ1) ⇓ (v, σ2)
                 *   -------------------------------------
                 *   (e1 e2, σ) ⇓ (v, σ2)
                 * 
                 * Differenza Critica:
                 *   - CBN: e2 NON viene valutato prima della sostituzione
                 *   - CBV: e2 viene valutato a v2, poi [v2/x]body
                 * 
                 * Conseguenze:
                 *   - Se x non usato in body: e2 mai valutato (efficiente!)
                 *   - Se x usato multiple volte: e2 ricalcolato ogni volta (inefficiente!)
                 *   - Se e2 diverge ma x non usato: CBN termina, CBV diverge
                 * 
                 * Esempio:
                 *   (fn x => 5) (while true do skip)
                 *   CBN: ⇓ 5  (loop mai valutato)
                 *   CBV: diverge (loop valutato prima)
                 *)
                | Syntax.App (e1, e2) =>
                    let val (v1, s1) = eval'_cbn (depth-1, e1, s)
                    in case v1 of
                        Syntax.Fn (x, t, body) =>
                        eval'_cbn (depth-1, Substitution.subst e2 x body, s1)
                        | _ => raise Fail ("Applicazione non su funzione: " ^ PrintExpr.printexp v1)
                    end
                
                (* Riduzione AppCBN (alias di App in CBN)
                 *
                 * Scopo: Preservare la compatibilità sintattica con applicazioni
                 * dichiarate esplicitamente CBN; semanticamente equivalente ad App qui.
                 *)
                | Syntax.AppCBN (e1, e2) =>
                    let val (v1, s1) = eval'_cbn (depth-1, e1, s)
                    in case v1 of
                        Syntax.Fn (x, t, body) => eval'_cbn (depth-1, Substitution.subst e2 x body, s1)
                        | _ => raise Fail ("Applicazione CBN non su funzione: " ^ PrintExpr.printexp v1)
                    end
                (* Riduzione Record (valutazione campi)
                 *
                 * Scopo: Valutare i campi del record secondo la semantica CBN
                 * delegando al modulo Records la logica di valutazione dei campi.
                 *)
                | Syntax.Record fields => 
                    (* Wrapper per eval'_cbn che nasconde il parametro depth *)
                    let fun eval_wrapper (e, st) = eval'_cbn (depth-1, e, st)
                    in Records.eval_fields eval_wrapper fields s end
                (* Riduzione Proj (proiezione campo)
                 *
                 * Scopo: Estrarre il valore del campo lab da un record valutato.
                 *)
                | Syntax.Proj (lab, e) => 
                    let val (v, s') = eval'_cbn (depth-1, e, s) 
                    in 
                        case v of 
                            Syntax.Record fields => (Records.lookup_field lab fields, s')
                          | _ => raise Fail ("Proiezione su espressione non-record: " ^ PrintExpr.printexp v) 
                    end
                (* Riduzione Let (binding)
                 *
                 * Scopo: Valutare e1 e sostituire il valore nel corpo; convenzionalmente
                 * Let valuta il binding anche in CBN in questa implementazione.
                 *)
                | Syntax.Let (x, t, e1, e2) => 
                    let val (v1, s1) = eval'_cbn (depth-1, e1, s) 
                    in eval'_cbn (depth-1, Substitution.subst v1 x e2, s1) end
                
                (* LetCBN: Let puro call-by-name
                 * 
                 * Regola:
                 *   let x = e1 in e2  ⇓  [e1/x]e2
                 * 
                 * e1 NON viene valutato, sostituito direttamente.
                 * Comportamento identico ad applicazione CBN.
                 *)
                | Syntax.LetCBN (x, t, e1, e2) => 
                    eval'_cbn (depth-1, Substitution.subst e1 x e2, s)
                
                (* Fixpoint call-by-name (lazy unfolding)
                 * 
                 * Semantica: fix e ⇓ e (fix e)
                 * 
                 * In CBN non serve wrapper:
                 *   - Espansione diretta: fix e = e (fix e)
                 *   - (fix e) non viene valutato grazie a lazy evaluation
                 *   - Ricorsione si innesca solo quando necessario
                 * 
                 * Confronto con CBV:
                 *   - CBN: espansione diretta, nessun wrapper
                 *   - CBV: richiede wrapper per evitare loop infinito immediato
                 *)
                | Syntax.Fix e =>
                    eval'_cbn (depth-1, Syntax.App (e, Syntax.Fix e), s)
                
                (* Rec: zucchero sintattico per Fix *)
                | Syntax.Rec (f, b) =>
                    eval'_cbn (depth-1, Syntax.Fix b, s)
                
                (* Riduzione FixV (variante del fix)
                 *
                 * Scopo: Trattato come Fix in CBN; distinzione principale è per CBV.
                 *)
                | Syntax.FixV e =>
                    eval'_cbn (depth-1, Syntax.App (e, Syntax.FixV e), s)
                
                (* RecV: zucchero sintattico per FixV *)
                | Syntax.RecV (f, b) =>
                    eval'_cbn (depth-1, Syntax.FixV b, s)
                (* Riduzione Cast (conversione di tipo runtime)
                 *
                 * Scopo: Valutare l'espressione interna e applicare la conversione di tipo
                 * sul valore risultante. Se la conversione fallisce viene rilanciata Fail.
                 *)
                | Syntax.Cast (t, e) =>
                    let val (v, s1) = eval'_cbn (depth-1, e, s) in
                        (Casts.value_cast_to_type (t, v), s1)
                        handle Fail msg => raise Fail msg
                    end
                (* Valutazione Ref (allocazione in memoria) - CBN
                 *
                 * Semantica: in call-by-name l'argomento non viene valutato
                 * prima della sostituzione in astratto; tuttavia, l'operatore
                 * `ref` descrive un effetto di memoria (allocazione) che richiede
                 * di ottenere il valore da memorizzare. In questa implementazione
                 * CBN valutiamo `e` fino a valore prima di allocare, seguendo
                 * una policy pragmatica coerente con le altre operazioni sullo
                 * store:
                 * 1. Valuta `e` (lazy nel resto del linguaggio, ma qui serve il valore)
                 * 2. Crea una locazione fresca `l` e aggiorna lo store con `(l,v)`.
                 * 3. Restituisce `Loc l` e il nuovo store.
                 *
                 * Forma di giudizio (semplificata):
                 *   (ref e, σ) ⇓ (loc l, σ[l ↦ v])  se (e, σ) ⇓ (v, σ1)
                 *
                 * Nota: Questo comportamento mantiene la coerenza degli effetti di
                 * memoria tra CBV e CBN nel runtime, evitando di conservare espressioni
                 * non valutate dentro lo store.
                 *)
                | Syntax.Ref e =>
                    let val (v, s1) = eval'_cbn (depth-1, e, s)
                        val l = Location.fresh_loc ()
                        val s' = (l, v) :: s1
                    in (Syntax.Loc l, s') end
            end
        in 
            (* Wrapper che inizializza il contatore depth *)
            fn (exp, s) => eval'_cbn (DivergenceGuard.get_bigstep_cbn_max (), exp, s)
        end
end;
