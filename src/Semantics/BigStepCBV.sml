(* =============================================================================
 * Scopo: Semantica Operazionale Big-Step Call-by-Value (Eager Evaluation)
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo implementa la semantica operazionale big-step con strategia
 * call-by-value (eager evaluation). Valuta espressioni DIRETTAMENTE al loro
 * valore finale in un unico "grande passo", senza mostrare stati intermedi.
 * 
 * ===== CARATTERISTICHE ARCHITETTURALI =====
 *
 * 1. Valutazione Diretta ai Valori:
 *    - NON restituisce OPTION type (nessun SOME/NONE)
 *    - Valutazione ricorsiva fino a valore o errore
 *    - Nessuno stato intermedio osservabile
 *
 * 2. Strategia Call-by-Value (Eager/Strict):
 *    - Argomenti valutati PRIMA dell'applicazione funzione
 *    - Operandi valutati PRIMA dell'applicazione operatori
 *    - Espressioni let valutate PRIMA della sostituzione
 *    - Campi record valutati completamente prima di formare valore
 *
 * 3. Ordine di Valutazione Left-to-Right:
 *    - Operatori: e1 prima, poi e2
 *    - Applicazione: funzione prima, argomento dopo
 *    - Sequenza: e1 prima di e2
 *    - Determinismo completo
 *
 * 4. Gestione Store:
 *    - Store passa attraverso valutazioni in sequenza
 *    - Threading esplicito del store (s → s1 → s2 → ...)
 *    - Effetti collaterali visibili in ordine left-to-right
 *
 * ===== DIFFERENZE SEMANTICHE =====
 *
 * vs SmallStep:
 *   - Big-step: NO stati intermedi, salta direttamente al risultato
 *
 * vs BigStepCBN:
 *   - CBV: valuta argomenti PRIMA (eager/strict)
 *   - CBN: sostituisce SENZA valutare (lazy)
 *   - CBV: può divergere su argomenti anche se non usati
 *   - CBN: diverge solo se argomento effettivamente usato
 *
 * ===== GIUDIZI DI VALUTAZIONE =====
 *
 * Forma: (e, σ) ⇓ (v, σ')
 * Leggi: "L'espressione e con store σ valuta a valore v con store finale σ'"
 *
 * ============================================================================= *)

structure BigStepCBV = struct

    (* =========================================================================
     * FUNZIONE DI VALUTAZIONE PRINCIPALE
     * ========================================================================= *)
    
    (* Valutatore big-step call-by-value con protezione divergenza
     * 
     * Scopo: Valutare espressioni direttamente a valori secondo semantica CBV
     *        con controllo della profondità di ricorsione per evitare divergenza
     * 
     * Tipo: expr * store -> expr * store
     * 
     * Parametri:
     *   - (exp, s): Espressione da valutare e store iniziale
     * Restituisce: (valore, store finale)
     * Solleva: Fail se errore runtime o timeout divergenza
     * 
     * Comportamento:
     *   Pattern matching esaustivo su tutti i costrutti.
     *   Per ogni costrutto:
     *   1. Controlla limite iterazioni (protezione divergenza)
     *   2. Valuta ricorsivamente le sottoespressioni (se necessario)
     *   3. Applica la regola semantica appropriata
     *   4. Restituisce valore e store aggiornato
     * 
     * Nota:
     *   Definita come funzione locale eval' dentro val eval_with_guard.
     *   Il contatore depth viene decrementato ad ogni chiamata ricorsiva.
     *)
    val eval =
        let
            fun eval' (depth, exp, s) = 
            let val _ = DivergenceGuard.check_iteration_limit (depth, "BigStepCBV", DivergenceGuard.get_bigstep_cbv_max (), exp)
            in case exp of
                (* Riduzione Integer (valore numerico)
                 *
                 * Scopo: Trattare i numeri interi come valori in forma normale
                 * nella semantica big-step.
                 *
                 * Comportamento:
                 *   - Restituisce il valore intero e lo store invariato.
                 *   - Non esegue ulteriori riduzioni locali (sono già valori).
                 *
                 * Nota:
                 *   In big-step i valori sono i punti finali della valutazione
                 *   e vengono propagati alle regole che li consumano.
                 *)
                Syntax.Integer n => (Syntax.Integer n, s)

                (* Riduzione Boolean (valore booleano)
                 *
                 * Scopo: Trattare i booleani true/false come valori in forma normale.
                 *
                 * Comportamento:
                 *   - Restituisce il booleano e lo store invariato.
                 *   - Usato come guardia nelle espressioni condizionali.
                 *)
                | Syntax.Boolean b => (Syntax.Boolean b, s)

                (* Riduzione Loc (valore locazione)
                 *
                 * Scopo: Trattare le locazioni come valori.
                 *
                 * Comportamento:
                 *   - Restituisce la locazione e lo store invariato.
                 *   - Le locazioni sono valori che possono essere passati, assegnati, etc.
                 *)
                | Syntax.Loc l => (Syntax.Loc l, s)

                (* Riduzione Skip (comando vuoto)
                 *
                 * Scopo: Rappresentare il completamento di un comando imperativo.
                 *
                 * Comportamento:
                 *   - Restituisce Skip e lo store invariato.
                 *   - Skip è un valore nella semantica imperativa del linguaggio.
                 *)
                | Syntax.Skip => (Syntax.Skip, s)
                (* Operatore Not unario
                 * 
                 * Regola CBV:
                 *   (e, σ) ⇓ (v, σ1)
                 *   --------------------
                 *   (not e, σ) ⇓ (not v, σ1)
                 * 
                 * Valuta e prima di applicare negazione
                 *)
                | Syntax.Not e =>
                    let
                        val (v, s1) = eval' (depth-1, e, s)
                    in
                        (Operators.apply_not v, s1)
                    end
                
                (* Operatori binari (aritmetici, confronto, booleani)
                 * 
                 * Regola CBV (left-to-right):
                 *   (e1, σ) ⇓ (v1, σ1)
                 *   (e2, σ1) ⇓ (v2, σ2)
                 *   ------------------------------
                 *   (e1 op e2, σ) ⇓ (v1 op v2, σ2)
                 *)
                | Syntax.Op (e1, opr, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                        val (v2, s2) = eval' (depth-1, e2, s1)
                    in
                        (Operators.apply_operator (v1, opr, v2), s2)
                    end
                (* Riduzione If (condizionale)
                 *
                 * Scopo: Valutare la guardia e scegliere il ramo corrispondente.
                 *
                 * Regola CBV (big-step):
                 *   (e1, σ) ⇓ (v1, σ1)
                 *   se v1 = true allora (e2, σ1) ⇓ (v, σ2)
                 *   se v1 = false allora (e3, σ1) ⇓ (v, σ2)
                 *
                 * Comportamento:
                 *   1. Valuta e1 a v1 con store s1.
                 *   2. Se v1 è booleano true/false valuta il ramo corrispondente
                 *      con lo store risultante.
                 *   3. Altrimenti solleva Fail (tipo guardia non booleano).
                 *)
                | Syntax.If (e1, e2, e3) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                    in
                        case v1 of
                            Syntax.Boolean true => eval' (depth-1, e2, s1)
                            | Syntax.Boolean false => eval' (depth-1, e3, s1)
                            | _ => raise Fail ("La condizione dell'if deve essere booleana, valore: " ^ PrintExpr.printexp v1)
                    end
                (* Riduzione Deref (lettura locazione)
                 *
                 * Scopo: Leggere il valore memorizzato in una locazione dello store.
                 *
                 * Regola:
                 *   se Store.lookup(s,l) = SOME n allora (deref l, s) ⇓ (n, s)
                 *
                 * Comportamento:
                 *   - Esegue lookup nella struttura di memoria.
                 *   - Restituisce il valore associato e lo store invariato.
                 *
                 * Solleva: Fail se la locazione non è definita nello store.
                 *)
                | Syntax.Deref e =>
                    let val (ve, s1) = eval' (depth-1, e, s)
                    in
                        case ve of
                            Syntax.Loc l => (case Store.lookup (s1, l) of SOME v => (v, s1) | NONE => raise Fail ("Locazione non definita: " ^ l))
                            | _ => raise Fail ("Dereferenziazione su valore non-loc: " ^ PrintExpr.printexp ve)
                    end
                (* Riduzione Assign (assegnamento)
                 *
                 * Scopo: Valutare l'espressione da assegnare e aggiornare lo store.
                 *
                 * Regole:
                 *   (e, σ) ⇓ (v, σ1)
                 *   se v è intero allora (l := e, σ) ⇓ (skip, σ1[l ↦ n])
                 *
                 * Comportamento:
                 *   1. Valuta l'espressione 'e' a un valore v e store s1.
                 *   2. Se v è un valore, prova ad aggiornare la locazione l nello store.
                 *   3. Se l'update ha successo restituisce Skip e il nuovo store;
                 *      altrimenti solleva Fail.
                 *
                 * Solleva: Fail su update fallito o se il valore non è un valore.
                 *)
                | Syntax.Assign (e1, e2) =>
                    let val (lv, s1) = eval' (depth-1, e1, s)
                    in
                        case lv of
                            Syntax.Loc l => (
                                let val (v2, s2) = eval' (depth-1, e2, s1)
                                in case Store.update (s2, (l, v2)) of
                                    SOME s' => (Syntax.Skip, s')
                                    | NONE => raise Fail ("Impossibile aggiornare la locazione: " ^ l)
                                end
                            )
                            | _ => raise Fail ("Assegnamento su non-loc: " ^ PrintExpr.printexp lv)
                    end
                (* Riduzione Seq (sequenza)
                 *
                 * Scopo: Eseguire prima e1 poi e2, propagando lo store.
                 *
                 * Regola big-step:
                 *   (e1, σ) ⇓ (_, σ1)
                 *   (e2, σ1) ⇓ (v, σ2)
                 *   --------------------------------
                 *   (e1; e2, σ) ⇓ (v, σ2)
                 *
                 * Comportamento:
                 *   - Valuta e1 ottenendo store intermedio s1, poi valuta e2 con s1.
                 *)
                | Syntax.Seq (e1, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                    in
                        eval' (depth-1, e2, s1)
                    end
                (* Riduzione While (ciclo)
                 *
                 * Scopo: Implementare il comportamento iterativo del while
                 * usando la semantica big-step.
                 *
                 * Regola:
                 *   Valuta la condizione; se true esegui il corpo e ricorri,
                 *   se false termina con Skip.
                 *
                 * Comportamento:
                 *   1. Valuta e1 a v1 con store s1.
                 *   2. Se v1 = true: valuta e2 con s1 ottenendo s2 e ricorsivamente
                 *      valuta while con s2.
                 *   3. Se v1 = false: termina con Skip e store s1.
                 *   4. Altrimenti solleva Fail se la condizione non è booleana.
                 *)
                | Syntax.While (e1, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                    in
                        case v1 of
                            Syntax.Boolean true =>
                                let
                                    val (_, s2) = eval' (depth-1, e2, s1)
                                in
                                    eval' (depth-1, Syntax.While (e1, e2), s2)
                                end
                            | Syntax.Boolean false => (Syntax.Skip, s1)
                            | _ => raise Fail ("La condizione del while deve essere booleana, valore: " ^ PrintExpr.printexp v1)
                    end
                (* Riduzione Choice (scelta non-deterministica)
                 *
                 * Scopo: Scegliere non-deterministicamente uno dei due rami.
                 *
                 * Comportamento:
                 *   - Valuta uno dei rami scelto casualmente (50/50).
                 *   - Utile per modellare comportamenti non deterministici nelle simulazioni.
                 *)
                | Syntax.Choice (e1, e2) =>
                    if RandomUtil.rand() < 0.5 then eval' (depth-1, e1, s) else eval' (depth-1, e2, s)
                (* Riduzione Parallel (approssimazione sequenziale)
                 *
                 * Scopo: Fornire un'interpretazione semplice della concorrenza
                 * in big-step tramite una delle possibili esecuzioni interleaved
                 * modellate in forma sequenziale.
                 *
                 * Comportamento:
                 *   - Valuta prima e1 e poi e2, threaded store dal primo al secondo.
                 *   - Restituisce Skip e lo store risultante dall'esecuzione di e2.
                 *
                 * Nota:
                 *   Big-step non è adatto a modellare pienamente la concorrenza;
                 *   qui offriamo una semantica deterministica che rappresenta
                 *   una possibile schedulazione (prima e1 poi e2).
                 *)
                | Syntax.Parallel (e1, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                        val (v2, s2) = eval' (depth-1, e2, s1)
                    in
                        (Syntax.Skip, s2)
                    end
                (* Riduzione Await (sezione critica)
                 *
                 * Scopo: Delegare la semantica di await al modulo SharedEvaluationCore
                 * che implementa la valutazione atomica del blocco protetto.
                 *
                 * Comportamento:
                 *   - La logica dettagliata (busy-wait, atomicità, valutazione del blocco)
                 *     è incapsulata in SharedEvaluationCore.eval_await.
                 *   - Qui si effettua il dispatch al modulo dedicato passando il
                 *     valutatore locale per preservare lo threading dello store.
                 *)
                | Syntax.Await (e1, e2) => 
                    (* Wrapper per eval' che nasconde il parametro depth *)
                    let fun eval_wrapper (e, st) = eval' (depth-1, e, st)
                    in SharedEvaluationCore.eval_await (e1, e2, s, eval_wrapper) end
                (* Variabili libere: errore (ambiente chiuso)
                 * 
                 * Nota: Il valutatore assume ambiente chiuso (closed terms).
                 *       Variabili devono essere sostituite prima di valutare.
                 *)
                | Syntax.Var x => raise Fail ("Variabile non definita: " ^ x)
                
                (* Funzioni: già valori (closure)
                 * 
                 * fn x:T => e è un valore, non richiede ulteriore valutazione.
                 * Store rimane invariato.
                 *)
                | Syntax.Fn (x, t, e) => (Syntax.Fn (x, t, e), s)
                
                (* Applicazione funzione (Call-by-Value)
                 * 
                 * Regola CBV:
                 *   (e1, σ) ⇓ (fn x:T.body, σ1)
                 *   (e2, σ1) ⇓ (v2, σ2)
                 *   cast v2 a tipo T ⇒ v2'
                 *   ([v2'/x]body, σ2) ⇓ (v, σ3)
                 *   -------------------------------------
                 *   (e1 e2, σ) ⇓ (v, σ3)
                 * 
                 * Passi critici CBV:
                 *   1. Valuta funzione e1 a closure
                 *   2. Valuta argomento e2 a valore v2 (EAGER!)
                 *   3. Type-check e cast v2 al tipo parametro
                 *   4. Sostituisci v2 in body
                 *   5. Valuta body sostituito
                 * 
                 * Nota: check_and_apply_fn_value gestisce type checking e sostituzione
                 *)
                | Syntax.App (e1, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                    in
                        case v1 of
                            Syntax.Fn (x, t, body) =>
                                let
                                    val (v2, s2) = eval' (depth-1, e2, s1)
                                in (
                                    case Casts.check_and_apply_fn_value (Syntax.Fn (x, t, body), v2, s2) of
                                        SOME (e', s') => eval' (depth-1, e', s')
                                        | NONE => raise Fail "Errore interno nell'applicazione"
                                )
                                end
                            | _ => raise Fail ("Applicazione non su funzione: " ^ PrintExpr.printexp v1)
                    end
                (* Riduzione AppCBN (applicazione call-by-name in contesto CBV)
                 *
                 * Scopo: Gestire applicazioni CBN quando presenti nel programma,
                 * supportando la sintassi ma ricordando che in CBV questo caso
                 * è trattato solo per esaustività.
                 *
                 * Comportamento:
                 *   - Valuta la funzione e1; se è una fn, sostituisce e2 direttamente
                 *     nel corpo senza valutarlo (sintassi CBN).
                 *   - In contesti CBV puro l'uso di AppCBN è raro; qui viene supportato.
                 *)
                | Syntax.AppCBN (e1, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                    in
                        case v1 of
                            Syntax.Fn (x, t, body) => eval' (depth-1, Substitution.subst e2 x body, s1)
                            | _ => raise Fail ("Applicazione CBN non su funzione (big-step CBV evaluator): " ^ PrintExpr.printexp v1)
                    end
                (* Riduzione Record (valutazione campi)
                 *
                 * Scopo: Valutare i campi di un record secondo la semantica CBV,
                 * costruendo il valore record completo.
                 *
                 * Comportamento:
                 *   - Delega al modulo Records che valuta i campi left-to-right
                 *     e ritorna il record valore insieme allo store aggiornato.
                 *)
                | Syntax.Record fields =>
                    (* Wrapper per eval' che nasconde il parametro depth *)
                    let fun eval_wrapper (e, st) = eval' (depth-1, e, st)
                    in Records.eval_fields eval_wrapper fields s end
                (* Riduzione Proj (proiezione campo)
                 *
                 * Scopo: Estrarre un campo etichettato da un record valutato.
                 *
                 * Comportamento:
                 *   1. Valuta l'espressione che produce il record.
                 *   2. Se il risultato è un record, usa Records.lookup_field
                 *      per ottenere il valore del campo e restituiscilo con lo store.
                 *   3. Se non è un record, solleva Fail.
                 *)
                | Syntax.Proj (lab, e) =>
                    let
                        val (v, s') = eval' (depth-1, e, s)
                    in
                        case v of
                            Syntax.Record fields => (Records.lookup_field lab fields, s')
                            | _ => raise Fail ("Proiezione su espressione non-record: " ^ PrintExpr.printexp v)
                    end
                (* Riduzione Let (binding Call-by-Value)
                 *
                 * Scopo: Valutare il binding e sostituire il valore adattato nel corpo.
                 *
                 * Regola:
                 *   (e1, σ) ⇓ (v1, σ1)
                 *   vcast = cast_T(v1)
                 *   ( [vcast/x]e2, σ1 ) ⇓ (v, σ2)
                 *   -------------------------------------------
                 *   (let x:T = e1 in e2, σ) ⇓ (v, σ2)
                 *
                 * Comportamento:
                 *   1. Valuta e1 a v1 con store s1.
                 *   2. Applica cast al valore per assicurarlo al tipo dichiarato.
                 *   3. Sostituisci vcast in e2 e valuta il corpo con s1.
                 *)
                | Syntax.Let (x, t, e1, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                    in
                        let val vcast = Casts.value_cast_to_type (t, v1) in eval' (depth-1, Substitution.subst vcast x e2, s1) end
                    end
                (* Riduzione LetCBN (let binding Call-by-Name incontrato in CBV)
                 *
                 * Nota: Nel valutatore CBV questo costrutto rappresenta una semantica
                 * diversa (sostituzione senza valutazione). Qui lo segnaliamo come errore
                 * per evitare comportamenti non intenzionali.
                 *)
                | Syntax.LetCBN (x, t, e1, e2) =>
                    raise Fail "LetCBN incontrato nel valutatore CBV big-step (caso non gestito qui)"
                (* Riduzione Cast (conversione di tipo runtime)
                 *
                 * Scopo: Applicare i controlli/trasformazioni di tipo a valori valutati.
                 *
                 * Comportamento:
                 *   1. Valuta l'espressione interna e a valore v con store s1.
                 *   2. Applica Casts.value_cast_to_type per ottenere il valore adattato.
                 *   3. Restituisce il valore adattato e lo store s1; in caso di errore
                 *      viene rilanciata l'eccezione Fail.
                 *
                 * Solleva: Fail se la conversione non è possibile.
                 *)
                | Syntax.Cast (t, e) =>
                    let
                        val (v, s1) = eval' (depth-1, e, s)
                    in (
                        (Casts.value_cast_to_type (t, v), s1)
                        handle Fail msg => raise Fail msg
                    )
                    end
                (* Valutazione Ref (allocazione in memoria) - CBV
                 *
                 * Semantica: in big-step call-by-value, l'argomento di `ref`
                 * viene valutato completamente prima di allocare. La regola
                 * procede quindi come segue:
                 * 1. Valuta `e` ottenendo un valore `v` e uno store intermedio `s1`.
                 * 2. Genera una locazione fresca `l` con `Location.fresh_loc()`.
                 * 3. Aggiorna lo store con la coppia `(l, v)` e restituisce
                 *    `Loc l` insieme al nuovo store.
                 *
                 * Forma di giudizio (semplificata):
                 *   (ref e, σ) ⇓ (loc l, σ[l ↦ v])  se (e, σ) ⇓ (v, σ1)
                 *
                 * Note:
                 * - Lo store risultante usa la rappresentazione cons-list
                 *   `(l, v) :: s1` coerente con gli altri aggiornamenti dello
                 *   store nel progetto.
                 * - Eventuali errori nell'allocazione vengono propagati come Fail.
                 *)
                | Syntax.Ref e =>
                    let
                        val (v, s1) = eval' (depth-1, e, s)
                        val l = Location.fresh_loc ()
                        val s' = (l, v) :: s1
                    in
                        (Syntax.Loc l, s')
                    end
                (* Fixpoint (Fix) per ricorsione generale
                 * 
                 * Semantica: fix f = f (fix f)
                 * 
                 * Implementazione CBV:
                 *   1. Valuta e a funzione (fn g:T->T. body)
                 *   2. Crea wrapper: fn z:T1. (fix e) z
                 *   3. Applica: e wrapper
                 *   4. Valuta risultato
                 * 
                 * Requisiti:
                 *   - e deve valutare a funzione
                 *   - Tipo funzione deve essere (T1->T2) -> (T1->T2)
                 * 
                 * Nota: Fix in CBV richiede wrapper per evitare divergenza immediata.
                 *       Il wrapper ritarda la ricorsione infinita.
                 *)
                | Syntax.Fix e =>
                    let
                        val (ve, s1) = eval' (depth-1, e, s)
                    in
                        (case ve of
                            Syntax.Fn (_, Types.Arrow (argT, resT), body) =>
                                let
                                    val param_type = Fixpoint.extract_wrapper_param_type body argT
                                    val wrapper = Fixpoint.create_fixpoint_wrapper (Syntax.Fix e) param_type
                                in
                                    eval' (depth-1, Syntax.App (ve, wrapper), s1)
                                end
                            | _ => raise Fail ("Runtime: il fix si aspetta un valore funzione, ottenuto: " ^ PrintExpr.printexp ve)
                        )
                    end
                
                (* FixV: Fixpoint value-safe (variante CBV sicura)
                 * 
                 * Identico a Fix ma esplicitamente documentato come CBV-safe.
                 * Implementazione condivisa con Fix.
                 * 
                 * Utilizzo: Preferito in contesti CBV per chiarezza semantica.
                 *)
                | Syntax.FixV e =>
                    let
                        val (ve, s1) = eval' (depth-1, e, s)
                    in
                        (case ve of
                            Syntax.Fn (_, Types.Arrow (argT, resT), body) =>
                                let
                                    val param_type = Fixpoint.extract_wrapper_param_type body argT
                                    val wrapper = Fixpoint.create_fixpoint_wrapper (Syntax.FixV e) param_type
                                in
                                    eval' (depth-1, Syntax.App (ve, wrapper), s1)
                                end
                            | _ => raise Fail ("Runtime: fixv si aspetta un valore funzione, ottenuto: " ^ PrintExpr.printexp ve)
                        )
                    end
                
                (* Zucchero sintattico: Rec espande a Fix
                 * rec f.body = fix body
                 *)
                | Syntax.Rec (f, b) =>
                    eval' (depth-1, Syntax.Fix b, s)
                
                (* Zucchero sintattico: RecV espande a FixV
                 * rec_v f.body = fixv body
                 *)
                | Syntax.RecV (f, b) =>
                    eval' (depth-1, Syntax.FixV b, s)
            end
        in
            (* Wrapper che inizializza il contatore depth *)
            fn (exp, s) => eval' (DivergenceGuard.get_bigstep_cbv_max (), exp, s)
        end

end;
