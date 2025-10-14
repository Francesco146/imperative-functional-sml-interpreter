(* =============================================================================
 * Scopo: Semantica Operazionale Small-Step (Riduzione Strutturale)
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo implementa la semantica operazionale small-step, che riduce
 * espressioni UN PASSO ALLA VOLTA mostrando tutti gli stati intermedi della
 * computazione. È il cuore dell'interprete e fornisce una visione dettagliata
 * del processo di valutazione.
 * 
 * ===== CARATTERISTICHE ARCHITETTURALI =====
 *
 * 1. Riduzione Incrementale:
 *    - Ogni chiamata a reduce esegue UN SOLO passo di riduzione
 *    - Restituisce SOME (expr', store') se riduzione possibile
 *    - Restituisce NONE se espressione è un valore (forma normale)
 *
 * 2. Regole di Congruenza:
 *    - Applicazione sistematica di regole contestuali
 *    - Riduzione depth-first delle sottoespressioni
 *    - Ordine di valutazione left-to-right esplicitamente implementato
 *
 * 3. Strategia Call-by-Value (Eager):
 *    - Argomenti valutati PRIMA dell'applicazione funzione
 *    - Operandi valutati PRIMA dell'applicazione operatori
 *    - Campi record valutati left-to-right prima di formare il valore
 *
 * 4. Strategia Call-by-Name per LetCBN e Fix:
 *    - LetCBN sostituisce l'espressione senza valutarla
 *    - Fix espande a applicazione call-by-name per supportare ricorsione lazy
 *
 * 5. Controllo Divergenza:
 *    - Limite configurabile di iterazioni (max_evaluate_iterations)
 *    - Protezione contro loop infiniti e fixpoint non terminanti
 *    - Errore esplicito quando limite superato
 *
 * ===== DIFFERENZE SEMANTICHE =====
 *
 * vs BigStepCBV:
 *   - Small-step: mostra TUTTI gli stati intermedi
 *   - Big-step: salta direttamente al risultato finale
 *   - Small-step: permette osservazione del processo di valutazione
 *
 * vs BigStepCBN:
 *   - Small-step: valuta argomenti prima (eager/strict)
 *   - Big-step CBN: sostituisce senza valutare (lazy)
 *
 * ===== GIUDIZI DI RIDUZIONE =====
 *
 * Forma: (e, σ) → (e', σ')
 * Leggi: "L'espressione e con store σ si riduce in un passo a e' con store σ'"
 *
 * Terminazione:
 *   (e, σ) → NONE ⟺ e è un valore (non ulteriormente riducibile)
 * ============================================================================= *)

structure SmallStep = struct
    
    (* =========================================================================
     * FUNZIONE DI RIDUZIONE PRINCIPALE
     * ========================================================================= *)
    
    (* Esegue un singolo passo di riduzione small-step
     * 
     * Scopo: Implementare le regole di riduzione strutturale del linguaggio
     *        secondo la semantica operazionale small-step
     * 
     * Tipo: expr * store -> (expr * store) option
     * 
     * Parametri:
     *   - (expr, store): Configurazione corrente (espressione + memoria)
     * 
     * Restituisce:
     *   - SOME (expr', store'): Riduzione riuscita, nuova configurazione
     *   - NONE: Nessuna riduzione possibile (espressione è valore o bloccata)
     * 
     * Comportamento:
     *   Pattern matching esaustivo su tutti i costrutti del linguaggio.
     *   Per ogni costrutto:
     *   1. Controlla se è un valore (→ NONE)
     *   2. Se ha sottoespressioni, controlla se riducibili
     *   3. Applica regola di riduzione o congruenza appropriata
     * 
     * Ordine di Valutazione (Call-by-Value):
     *   - Operatori: left-to-right (e1 prima, poi e2)
     *   - Applicazione: funzione prima, argomento dopo
     *   - Record: campi da sinistra a destra
     *   - Sequenza: e1 prima di e2
     *
     * Ordine di Valutazione (Call-by-Name):
     *   - LetCBN: sostituisce senza valutare
     *   - Fix: espande a applicazione call-by-name
     *)
    (* Riduzione Integer (valore numerico)
     *
     * Semantica: I numeri interi sono valori in forma normale.
     *
     * Comportamento:
     *   - NONE: gli interi non si riducono ulteriormente
     *   - Rappresentano valori immutabili senza sottoespressioni
     *
     * Nota:
     *   Sono utilizzati come valori immediati nelle regole delta
     *   degli operatori aritmetici e nei confronti.
     *)
    fun reduce (Syntax.Integer n, s) = NONE
        
        (* Riduzione Boolean (valore booleano)
         *
         * Semantica: I booleani true/false sono valori in forma normale.
         *
         * Comportamento:
         *   - NONE: i booleani non si riducono ulteriormente
         *   - Utilizzati come guardie nelle espressioni condizionali
         *
         * Nota:
         *   Le regole che consumano booleani (If, While) si aspettano
         *   una forma valore booleano per decidere il ramo.
         *)
        | reduce (Syntax.Boolean b, s) = NONE  
        (* Riduzione operatori binari (aritmetici, confronto, booleani)
         * 
         * Semantica: Valutazione left-to-right strict (call-by-value)
         * 
         * Regole:
         *   1. Se e1 e e2 sono entrambi valori: applica operatore (regola delta)
         *   2. Se solo e1 è valore: riduci e2 (congruenza destra)
         *   3. Altrimenti: riduci e1 (congruenza sinistra)
         * 
         * L'ordine garantisce valutazione deterministica left-to-right
         *)
        | reduce (Syntax.Op (e1,opr,e2),s) = (
            if (Values.is_value e1 andalso Values.is_value e2) then
                SOME(Operators.apply_operator (e1, opr, e2), s)
            else if (Values.is_value e1) then
                case reduce (e2,s) of
                    SOME (e2',s') => SOME (Syntax.Op(e1,opr,e2'),s')
                    | NONE => NONE
            else
                case reduce (e1,s) of
                    SOME (e1',s') => SOME(Syntax.Op(e1',opr,e2),s')
                    | NONE => NONE
        )
        
        (* Riduzione operatore Not (negazione logica unaria)
         * 
         * Regole:
         *   1. Se e è valore: applica not (regola delta)
         *   2. Altrimenti: riduci e (congruenza)
         *)
        | reduce (Syntax.Not e, s) = (
            if Values.is_value e then
                SOME (Operators.apply_not e, s)
            else
                case reduce (e, s) of
                    SOME (e', s') => SOME (Syntax.Not e', s')
                    | NONE => NONE
        )
        
        (* Riduzione If-then-else (condizionale)
         * 
         * Regole:
         *   - if true then e2 else e3  → e2
         *   - if false then e2 else e3 → e3
         *   - if e1 then e2 else e3    → if e1' then e2 else e3  (se e1 → e1')
         * 
         * Nota: Solo la condizione viene valutata, il ramo non scelto
         *       non viene mai valutato (lazy sui rami)
         *)
        | reduce (Syntax.If (e1,e2,e3),s) = (
            case e1 of
                Syntax.Boolean(true) => SOME(e2,s)
                | Syntax.Boolean(false) => SOME(e3,s)
                | _ => (
                    case reduce (e1,s) of
                        SOME(e1',s') => SOME(Syntax.If(e1',e2,e3),s')
                        | NONE => NONE
                )
        )
        
        (* Riduzione Deref (dereferenziamento locazione)
         * 
         * Semantica: Lettura del valore memorizzato in una locazione
         * 
         * Regola:
         *   σ(l) = n
         *   --------------------
         *   (!l, σ) → (n, σ)
         * 
         * Comportamento:
         *   - Deref è già completamente valutato (non ha sottoespressioni)
         *   - Lookup immediato nello store
         *   - Restituisce valore intero memorizzato
         *   - Store rimane invariato (operazione read-only)
         * 
         * Solleva: Fail se locazione non definita nello store
         *)
        | reduce (Syntax.Deref l,s) = (
            case Store.lookup (s,l) of
                SOME n => SOME(Syntax.Integer n,s)
                | NONE => raise Fail ("Locazione non definita: " ^ l)
            )
        
        (* Riduzione Assign (assegnamento)
         * 
         * Semantica: Modifica del valore in una locazione dello store
         * 
         * Regole:
         *   σ' = σ[l ↦ n]
         *   ------------------------------
         *   (l := n, σ) → (skip, σ')
         *   
         *   (e, σ) → (e', σ')
         *   ------------------------------
         *   (l := e, σ) → (l := e', σ')
         * 
         * Comportamento:
         *   1. Se e è valore intero: aggiorna store e restituisce Skip
         *   2. Altrimenti: riduci e (congruenza)
         * 
         * Nota:
         *   Solo valori interi possono essere assegnati.
         *   L'assegnamento completato diventa Skip.
         * 
         * Solleva: Fail se locazione non aggiornabile o tipo errato
         *)
        | reduce (Syntax.Assign (l,e),s) = (
            case e of
                Syntax.Integer n => (
                    case Store.update (s,(l,n)) of
                        SOME s' => SOME(Syntax.Skip, s')   (* Assegna valore intero alla locazione, l'assegnamento è completato e si trasforma in Skip *)
                        | NONE => raise Fail ("Impossibile aggiornare la locazione: " ^ l)
                )
                | _ => (
                    case reduce (e,s) of
                        SOME (e',s') => SOME(Syntax.Assign (l,e'), s') (* Riduci l'espressione per prima *)
                        | NONE => NONE
                )
        )
        
        (* Riduzione While (ciclo iterativo)
         * 
         * Semantica: Unfolding del ciclo in forma if-then-else
         * 
         * Regola di riscrittura:
         *   while e1 do e2  →  if e1 then (e2; while e1 do e2) else skip
         * 
         * Comportamento:
         *   Espande il while in un condizionale che:
         *   - Se e1 è vero: esegue e2 e ricorre
         *   - Se e1 è falso: termina con skip
         * 
         * Nota:
         *   Questa è la regola standard di traduzione dei cicli.
         *   Il while non viene valutato direttamente, ma riscritto
         *   in forma if-seq per sfruttare le regole esistenti.
         *   Ogni iterazione causa un nuovo unfolding.
         *)
        | reduce (Syntax.While (e1,e2),s) = SOME(Syntax.If(e1,Syntax.Seq(e2,Syntax.While(e1,e2)),Syntax.Skip),s)
        
        (* Riduzione Skip (comando vuoto)
         * 
         * Semantica: Skip è un valore (forma normale)
         * 
         * Comportamento:
         *   NONE - skip non si riduce ulteriormente.
         *   Rappresenta il completamento di un comando imperativo.
         * 
         * Utilizzo:
         *   - Risultato di assegnamenti
         *   - Corpo vuoto di costrutti imperativi
         *   - Terminazione di sequenze
         *)
        | reduce (Syntax.Skip,s) = NONE
        
        (* Riduzione Seq (sequenza)
         * 
         * Semantica: Esecuzione sequenziale left-to-right
         * 
         * Regole:
         *   ----------------------
         *   (skip; e2, σ) → (e2, σ)
         *   
         *   (e1, σ) → (e1', σ')
         *   --------------------------------
         *   (e1; e2, σ) → (e1'; e2, σ')
         * 
         * Comportamento:
         *   1. Se e1 = Skip: scarta e1, continua con e2
         *   2. Altrimenti: riduci e1 mantenendo e2 in attesa
         * 
         * Nota:
         *   Ordine di valutazione strettamente left-to-right.
         *   e2 non viene mai toccato finché e1 non diventa Skip.
         *)
        | reduce (Syntax.Seq (e1,e2),s) = (
            case e1 of
                Syntax.Skip => SOME(e2,s)  (* Prima espressione completata, passa alla seconda *)
                | _ => (
                    case reduce (e1,s) of
                        SOME (e1',s') => SOME(Syntax.Seq (e1',e2), s') (* Riduci la prima espressione *)
                        | NONE => NONE
                )
        )
        (* Riduzione Choice (scelta non-deterministica)
         * 
         * Semantica: Seleziona non-deterministicamente uno dei due rami
         * 
         * Comportamento:
         *   - Se entrambi i rami possono ridursi: scelta casuale (50/50)
         *   - Se solo un ramo può ridursi: seleziona quello
         *   - Se nessun ramo può ridursi: deadlock (NONE)
         * 
         * Implementazione:
         *   Usa RandomUtil.rand() per decisione non-deterministica.
         *   La probabilità può essere modificata per favorire un ramo.
         * 
         * Nota Didattica:
         *   Choice rappresenta NON-DETERMINISMO INTERNO (angelic choice).
         *   Diverso da parallelismo: qui solo UN ramo viene eseguito.
         *)
        | reduce (Syntax.Choice(e1, e2), s) = (
            case (reduce(e1, s), reduce(e2, s)) of
                (SOME(e1', s1'), SOME(e2', s2')) =>
                    if RandomUtil.rand() < 0.5 then SOME(e1', s1')
                    else SOME(e2', s2')
                |(SOME(e1', s1'), NONE) => SOME(e1', s1')
                |(NONE, SOME(e2', s2')) => SOME(e2', s2')
                |(NONE, NONE) => NONE
        )
        
        (* Riduzione Parallel (esecuzione parallela interleaved)
         * 
         * Semantica: Interleaving non-deterministico di due processi
         * 
         * Comportamento:
         *   - Se un processo è Skip: continua solo con l'altro
         *   - Se entrambi possono ridursi: scelta non-deterministica
         *   - Se solo uno può ridursi: esegui quello
         *   - Se nessuno può ridursi: deadlock
         * 
         * Semantica Interleaving:
         *   In ogni passo, SOLO UN processo fa un passo di riduzione.
         *   Questo modella concorrenza con scheduling non-deterministico.
         *)
        | reduce (Syntax.Parallel(e1, e2), s) = (
            case e1 of
                Syntax.Skip => SOME(e2, s)
                | _ => (
                    case e2 of
                        Syntax.Skip => SOME(e1, s)
                        | _ => case(reduce(e1, s), reduce(e2, s)) of
                                    (SOME(e1', s1'), SOME(e2', s2')) =>
                                        if RandomUtil.rand() < 0.5 then SOME(Syntax.Parallel(e1', e2), s1')
                                        else SOME(Syntax.Parallel(e1, e2'), s2')
                                    |(SOME(e1', s1'), NONE) => SOME(Syntax.Parallel(e1', e2), s1')
                                    |(NONE, SOME(e2', s2')) => SOME(Syntax.Parallel(e1, e2'), s2')
                                    |(NONE, NONE) => NONE
                )
        )
        
        (* Riduzione Await (sezione critica condizionale)
         * 
         * Semantica: Await e1 protect e2 end
         *   - Busy-waiting finché e1 non diventa true
         *   - Quando e1 = true, esegue e2 ATOMICAMENTE
         * 
         * Comportamento:
         *   1. Valuta completamente e1 fino a valore booleano
         *   2. Se true: valuta completamente e2 atomicamente
         *   3. Se false: riprova (busy waiting)
         * 
         * Atomicità:
         *   L'intera valutazione di e2 avviene in UN SOLO PASSO di reduce.
         *   Nessun altro processo può interleave durante l'esecuzione di e2.
         *   Garantisce proprietà di mutua esclusione.
         * 
         * Funzione evaluate locale:
         *   Valuta espressione fino a forma normale (helper per atomicità)
         *)
        | reduce(Syntax.Await(e1, e2), s) =
            let fun evaluate(e, s) = case reduce(e, s) of
                                        NONE => (e, s)
                                        | SOME(e', s') => evaluate(e', s')
            in (
                case evaluate(e1, s) of
                    (Syntax.Boolean true, s') => (
                        case evaluate(e2, s') of
                            (Syntax.Skip, s'') => SOME(Syntax.Skip, s'')
                            | _ => SOME(Syntax.Await(e1, e2), s)
                    )
                    | (Syntax.Boolean false, s') => SOME(Syntax.Await(e1, e2), s)
                    | _ => NONE
            )
            end
        (* Riduzione Parallel (interleaving di processi)
         *
         * Semantica: Interleaving non-deterministico di due processi
         *
         * Regole (informali):
         *   - Se un processo è Skip: continua solo con l'altro
         *   - Se entrambi possono ridursi: scegli non-deterministicamente uno dei due
         *   - Se solo uno può ridursi: esegui quello
         *   - Se nessuno può ridursi: deadlock (NONE)
         *
         * Comportamento:
         *   1. Controlla se uno dei processi è Skip e favoriscilo per completare
         *   2. Altrimenti, prova a ridurre entrambi e scegli (casualmente) quale avanzare
         *   3. Mantieni store coerente col processo che ha fatto il passo
         *
         * Nota didattica:
         *   Questo modello rappresenta concorrenza tramite scheduling a passi singoli
         *   (interleaving). Non è un modello preemptive reale ma permette studiare
         *   proprietà di mutua esclusione e deadlock.
         *)
        | reduce (Syntax.Parallel(e1, e2), s) = (
            case e1 of
                Syntax.Skip => SOME(e2, s)
                | _ => (
                    case e2 of
                        Syntax.Skip => SOME(e1, s)
                        | _ => case(reduce(e1, s), reduce(e2, s)) of
                                    (SOME(e1', s1'), SOME(e2', s2')) =>
                                        if RandomUtil.rand() < 0.5 then SOME(Syntax.Parallel(e1', e2), s1')
                                        else SOME(Syntax.Parallel(e1, e2'), s2')
                                    |(SOME(e1', s1'), NONE) => SOME(Syntax.Parallel(e1', e2), s1')
                                    |(NONE, SOME(e2', s2')) => SOME(Syntax.Parallel(e1, e2'), s2')
                                    |(NONE, NONE) => NONE
                )
        )
        (* Riduzione Await (sezione critica con atomicità)
         *
         * Semantica: Await e1 protect e2 end valuta e2 atomically quando e1 è true
         *
         * Regole operative:
         *   - Valuta ripetutamente e1 fino a ottenere un booleano
         *   - Se true: valuta completamente e2 in modo atomic (fino a Skip)
         *   - Se false: rimane in busy-waiting (ritorna SAME Await per riprovare)
         *
         * Comportamento:
         *   1. evaluate: helper che riduce un'espressione fino alla forma normale
         *   2. Se evaluate(e1) = (Boolean true, s'): allora evaluate(e2) fino a termine;
         *      - se e2 riduce a Skip con store s'': restituisce SOME(Skip, s'')
         *      - altrimenti: l'await rimane bloccato (SOME Await)
         *   3. Se evaluate(e1) = (Boolean false, _): rimane in attesa (SOME Await)
         *   4. Altrimenti: FAIL semantic (condizione non booleana) -> NONE
         *
         * Nota:
         *   L'atomicità qui è semantica: valutiamo completamente e2 prima di esporre
         *   ulteriori passi di altri processi; questo modello evita interleaving
         *   durante l'esecuzione del blocco protetto.
         *)
        | reduce(Syntax.Await(e1, e2), s) =
            let fun evaluate(e, s) = case reduce(e, s) of
                                        NONE => (e, s)
                                        | SOME(e', s') => evaluate(e', s')
            in (
                case evaluate(e1, s) of
                    (Syntax.Boolean true, s') => (
                        case evaluate(e2, s') of
                            (Syntax.Skip, s'') => SOME(Syntax.Skip, s'')
                            | _ => SOME(Syntax.Await(e1, e2), s)
                    )
                    | (Syntax.Boolean false, s') => SOME(Syntax.Await(e1, e2), s)
                    | _ => NONE
            )
            end
    (* Riduzione Var (variabile libera)
     *
     * Semantica: Le variabili libere non si riducono autonomamente.
     *
     * Comportamento:
     *   - NONE: indica che la variabile è rimasta non risolta.
     *   - In un programma ben formato (closed terms) non dovrebbero apparire
     *     Var durante la valutazione; la loro presenza segnala un errore di
     *     sostituzione o un termine non chiuso.
     *)
    | reduce (Syntax.Var x, s) = NONE

    (* Riduzione Fn (lambda / closure)
     *
     * Semantica: Le funzioni (fn x:T => e) sono valori in forma normale.
     *
     * Comportamento:
     *   - NONE: la lambda non si riduce ulteriormente finché non viene applicata
     *   - Rappresenta una closure lessicale (il corpo non viene valutato ora)
     *)
    | reduce (Syntax.Fn (x, t, e), s) = NONE

    (* Riduzione Cast (conversione di tipo runtime)
     *
     * Scopo: Applicare cast di runtime sui valori quando necessario e
     *        ridurre il sotto-argomento se non è ancora un valore.
     *
     * Panoramica:
     *   - I cast sono controlli/trasformazioni che cercano di adattare un
     *     valore ad un tipo atteso secondo le regole del modulo Casts.
     *   - Se l'argomento non è un valore, si riduce per congruenza.
     *   - Se l'argomento è valore, si chiama
     *     Casts.value_cast_to_type per effettuare la conversione o sollevare
     *     eccezione in caso di incompatibilità.
     *
     * Regole:
     *   - (cast T v, σ) → (v', σ)   se v è valore e v' = cast_T(v)
     *   - (cast T e, σ) → (cast T e', σ')  se (e, σ) → (e', σ')
     *
     * Comportamento:
     *   1. Se 'e' è un valore (Values.is_value) -> applica Casts.value_cast_to_type
     *      e restituisci il valore convertito mantenendo lo store.
     *   2. Se 'e' non è valore -> riduci e per congruenza e costruisci
     *      nuovamente l'espressione cast con il sotto-argomento ridotto.
     *
     * Solleva: Fail quando la conversione non è possibile o viene segnalata
     *         da Casts.value_cast_to_type.
     *)
    | reduce (Syntax.Cast (t, e), s) = (
            if Values.is_value e then (
                SOME (Casts.value_cast_to_type (t, e), s)
                handle Fail msg => raise Fail msg
            ) else (
                case reduce (e, s) of
                    SOME (e', s') => SOME (Syntax.Cast (t, e'), s')
                | NONE => NONE
            )
        )
        
        (* Riduzione App (applicazione funzione Call-by-Value)
         * 
         * Semantica: Applicazione strict con valutazione eager dell'argomento
         * 
         * Regole:
         *   check_and_apply_fn_value gestisce type check e sostituzione
         *   ----------------------------------------------------------
         *   ((fn x:T.body) v, σ) → ([v/x]body, σ')
         *   
         *   v1 è valore, (e2, σ) → (e2', σ')
         *   -----------------------------------------
         *   (v1 e2, σ) → (v1 e2', σ')
         *   
         *   (e1, σ) → (e1', σ')
         *   -----------------------------------------
         *   (e1 e2, σ) → (e1' e2, σ')
         * 
         * Comportamento Call-by-Value:
         *   1. Se e1 = (fn x:T.body) e e2 è valore:
         *      - Type check: verifica v2 compatibile con T
         *      - Cast se necessario: v2' = cast(T, v2)
         *      - Sostituzione: [v2'/x]body
         *   2. Se e1 è valore ma e2 non lo è: riduci e2
         *   3. Altrimenti: riduci e1
         * 
         * Ordine CBV:
         *   Funzione valutata prima, poi argomento, poi applicazione.
         * 
         * Nota:
         *   check_and_apply_fn_value gestisce type checking e
         *   restituisce SOME (body_sostituito, store) se OK
         *)
        | reduce (Syntax.App (e1, e2), s) = (
            case e1 of
                Syntax.Fn (x, t, body) =>
                    if Values.is_value e2 then 
                        Casts.check_and_apply_fn_value (Syntax.Fn (x, t, body), e2, s)
                    else (
                        case reduce (e2, s) of 
                            SOME (e2', s') => SOME (Syntax.App (Syntax.Fn (x, t, body), e2'), s') 
                            | NONE => NONE
                    )
                | _ => (
                    case reduce (e1, s) of
                        SOME (e1', s') => SOME (Syntax.App (e1', e2), s')
                        | NONE => NONE
                    )
        )
        
        (* Riduzione AppCBN (applicazione Call-by-Name)
         * 
         * Semantica: Applicazione lazy senza valutazione argomento
         * 
         * Regole:
         *   ----------------------------------------------
         *   ((fn x:T.body) e2, σ) → ([e2/x]body, σ)
         *   
         *   (e1, σ) → (e1', σ')
         *   ----------------------------------------------
         *   (e1 e2, σ)_CBN → (e1' e2, σ')_CBN
         * 
         * Comportamento Call-by-Name:
         *   1. Se e1 = (fn x:T.body):
         *      - Sostituisce e2 DIRETTAMENTE (senza valutare)
         *      - Nessun type check preventivo
         *      - e2 sarà valutato solo se/quando necessario in body
         *   2. Altrimenti: riduci e1 (congruenza)
         * 
         * Differenza Critica vs App (CBV):
         *   - AppCBN: NON attende che e2 diventi valore
         *   - App: valuta e2 completamente prima di sostituire
         * 
         * Conseguenze:
         *   - Argomenti non usati mai valutati (efficiente)
         *   - Argomenti usati N volte valutati N volte (inefficiente)
         *   - Può terminare quando CBV divergerebbe
         * 
         * Esempio:
         *   (fn x => 5) (while true do skip)
         *   - AppCBN: → 5 (loop mai valutato)
         *   - App: diverge (loop valutato prima)
         *)
        | reduce (Syntax.AppCBN (e1, e2), s) = (
            case e1 of
                Syntax.Fn (x, t, body) =>
                    SOME (Substitution.subst e2 x body, s)
            | _ => (
                    case reduce (e1, s) of
                        SOME (e1', s') => SOME (Syntax.AppCBN (e1', e2), s')
                    | NONE => NONE
                )
        )
        
        (* Riduzione Record (costruzione record)
         * 
         * Semantica: Valutazione left-to-right dei campi
         * 
         * Regole:
         *   Tutti i campi sono valori
         *   ---------------------------------------
         *   {l1=v1,...,ln=vn} è valore (NONE)
         *   
         *   (ei, σ) → (ei', σ')  (i = primo campo non-valore)
         *   ---------------------------------------------------
         *   ({...,li=ei,...}, σ) → ({...,li=ei',...}, σ')
         * 
         * Comportamento:
         *   1. Se tutti i campi sono valori: record completo (NONE)
         *   2. Altrimenti: riduci il campo non-valore più a sinistra
         * 
         * Ordine di Valutazione:
         *   Strict left-to-right: l1, poi l2, poi l3, ...
         *   Garantisce determinismo e osservabilità degli effetti.
         * 
         * Funzione Helper aux:
         *   Scansiona campi da sinistra, riducendo il primo non-valore.
         *   Accumula campi già valutati per ricostruire record.
         *)
        | reduce (Syntax.Record fields, s) = (
            if Records.all_fields_values fields then
                NONE
            else
                let fun aux acc [] = NONE
                    | aux acc ((lab,e)::rest) =
                        if Values.is_value e then aux (acc @ [(lab,e)]) rest
                        else (
                            case reduce (e,s) of
                                SOME (e', s') => SOME (Syntax.Record (acc @ [(lab,e')] @ rest), s')
                                | NONE => NONE
                        )
                in aux [] fields end
        )
        
        (* Riduzione Proj (proiezione campo record)
         * 
         * Semantica: Estrazione di un campo da un record
         * 
         * Regole:
         *   {l1=v1,...,li=vi,...,ln=vn}  (li = lab)
         *   ------------------------------------------
         *   (lab {l1=v1,...,ln=vn}, σ) → (vi, σ)
         *   
         *   (e, σ) → (e', σ')
         *   ------------------------------------------
         *   (lab e, σ) → (lab e', σ')
         * 
         * Comportamento:
         *   1. Se e = Record fields:
         *      - Cerca campo con etichetta 'lab'
         *      - Se valore: estrae e restituisce
         *      - Altrimenti: NONE (campo non completamente ridotto)
         *   2. Se e non è record: riduci e (congruenza)
         * 
         * Nota:
         *   Records.lookup_field gestisce la ricerca e solleva
         *   Fail se campo non presente.
         * 
         * Solleva: Fail se campo non esiste nel record
         *)
        | reduce (Syntax.Proj (lab, e), s) = (
            case e of
                Syntax.Record fields => (
                    let val v = Records.lookup_field lab fields
                    in
                        if Values.is_value v then SOME (v, s) else NONE
                    end
                )
                | _ => (
                    case reduce (e,s) of
                        SOME (e', s') => SOME (Syntax.Proj (lab, e'), s')
                    | NONE => NONE
                )
        )
        
        (* Riduzione Let (let binding Call-by-Value)
         * 
         * Semantica: Valutazione eager del binding, poi sostituzione
         * 
         * Regole:
         *   v1 è valore, vcast = cast(t, v1)
         *   ---------------------------------------------
         *   (let x:t = v1 in e2, σ) → ([vcast/x]e2, σ)
         *   
         *   (e1, σ) → (e1', σ')
         *   ---------------------------------------------
         *   (let x:t = e1 in e2, σ) → (let x:t = e1' in e2, σ')
         * 
         * Comportamento Call-by-Value:
         *   1. Se e1 è valore:
         *      - Cast v1 al tipo annotato t
         *      - Sostituisce vcast in e2: [vcast/x]e2
         *   2. Altrimenti: riduci e1 (congruenza)
         * 
         * Type Safety:
         *   Il cast garantisce che il valore sostituito rispetti
         *   il tipo dichiarato 't', preservando type safety.
         * 
         * Ordine CBV:
         *   e1 completamente valutato PRIMA della sostituzione in e2.
         *)
        | reduce (Syntax.Let (x, t, e1, e2), s) =
            if Values.is_value e1 then
                let
                    val vcast = Casts.value_cast_to_type (t, e1)
                in SOME (Substitution.subst vcast x e2, s) end
            else
                (
                    case reduce (e1, s) of
                        SOME (e1', s') => SOME (Syntax.Let (x, t, e1', e2), s')
                        | NONE => NONE
                )
        
        (* Riduzione LetCBN (let binding Call-by-Name)
         * 
         * Semantica: Sostituzione lazy senza valutazione binding
         * 
         * Regola:
         *   -----------------------------------------------
         *   (let x:t = e1 in e2, σ)_CBN → ([e1/x]e2, σ)
         * 
         * Comportamento Call-by-Name:
         *   - Sostituisce e1 DIRETTAMENTE in e2 (senza valutare)
         *   - Nessun cast preventivo
         *   - e1 sarà valutato solo se/quando x è usato in e2
         * 
         * Differenza Critica vs Let (CBV):
         *   - LetCBN: sostituzione immediata, valutazione ritardata
         *   - Let: valutazione immediata, poi sostituzione
         * 
         * Conseguenze:
         *   - Se x non usato: e1 mai valutato (efficiente!)
         *   - Se x usato N volte: e1 valutato N volte (inefficiente!)
         *   - Può terminare quando Let divergerebbe
         * 
         * Esempio:
         *   let x = (while true do skip) in 5
         *   - LetCBN: → 5 (loop mai valutato)
         *   - Let: diverge (loop valutato prima)
         *)
        | reduce (Syntax.LetCBN (x, t, e1, e2), s) =
            SOME (Substitution.subst e1 x e2, s)
        
        (* Riduzione Fix (fixpoint per ricorsione generale)
         * 
         * Semantica: Unfolding call-by-name del punto fisso
         * 
         * Regola di espansione:
         *   fix e  →  e (fix e)  [usando AppCBN]
         * 
         * Comportamento:
         *   - Espande fix in applicazione di e a se stesso
         *   - Usa AppCBN per evitare valutazione immediata di (fix e)
         *   - (fix e) sostituito SENZA valutare (lazy)
         * 
         * Perché AppCBN:
         *   Se usassimo App (CBV), (fix e) verrebbe valutato prima
         *   dell'applicazione, causando espansione infinita immediata.
         *   AppCBN ritarda la valutazione permettendo terminazione.
         * 
         * Esempio Classico (Fattoriale):
         *   fix (fn f => fn n => if n=0 then 1 else n * f(n-1))
         *   → (fn f => ...) (fix (fn f => ...))
         *   Espansione lazy avviene solo quando f è chiamato.
         * 
         * Requisiti:
         *   - e deve valutare a funzione (fn x:T.body)
         *   - Tipo tipicamente (T->T) -> (T->T)
         *)
        | reduce (Syntax.Fix e, s) = (
            SOME (Syntax.AppCBN (e, Syntax.Fix e), s)
        )
        
        (* Riduzione FixV (fixpoint value-safe per CBV)
         * 
         * Semantica: Unfolding CBV-safe con wrapper protettivo
         * 
         * Regole:
         *   e = fn g:(T1->T2). body, argT = T1
         *   wrapper = fn z:T1. (fixv e) z
         *   ------------------------------------------
         *   (fixv e, σ) → (e wrapper, σ)
         *   
         *   e non valore, (e, σ) → (e', σ')
         *   ------------------------------------------
         *   (fixv e, σ) → (fixv e', σ')
         * 
         * Comportamento:
         *   1. Se e = (fn g:(T1->T2).body):
         *      - Estrae tipo parametro T1 da Arrow type
         *      - Crea wrapper: fn z:T1. (fixv e) z
         *      - Applica: e wrapper (usa App CBV standard)
         *   2. Se e è valore ma non funzione tipata: Fail
         *   3. Se e non è valore: riduci e (congruenza)
         * 
         * Perché Wrapper:
         *   In CBV, fix e → e (fix e) causerebbe valutazione immediata
         *   di (fix e), portando a espansione infinita. Il wrapper
         *   ritarda la valutazione inserendo una lambda.
         * 
         * Meccanismo:
         *   fixv e → e (fn z. (fixv e) z)
         *   Quando la funzione ricorsiva chiama se stessa (z applicato),
         *   (fixv e) viene espanso nuovamente, creando ricorsione lazy.
         * 
         * Differenza vs Fix:
         *   - Fix: usa AppCBN (lazy)
         *   - FixV: usa wrapper + App (CBV-safe)
         *   - Entrambi supportano ricorsione ma con strategie diverse
         * 
         * Requisiti Tipo:
         *   e deve avere tipo (T1->T2) -> (T1->T2) dove:
         *   - T1 è tipo del parametro ricorsivo
         *   - T2 è tipo del risultato
         * 
         * Solleva:
         *   Fail se e è valore ma non funzione con tipo Arrow corretto
         *)
        | reduce (Syntax.FixV e, s) = (
            case e of
                Syntax.Fn (_, Types.Arrow (argT, resT), _) =>
                    let
                        val wrapper = Fixpoint.create_fixpoint_wrapper (Syntax.FixV e) argT
                    in
                        SOME (Syntax.App (e, wrapper), s)
                    end
                | _ => (
                    if Values.is_value e then
                        raise Fail "Runtime: fixv si aspetta una funzione il cui parametro ha tipo freccia"
                    else (
                        case reduce (e, s) of
                            SOME (e', s') => SOME (Syntax.FixV e', s')
                          | NONE => NONE
                    )
                )
        )

    (* Zucchero sintattico: Rec/RecV espandono a Fix/FixV
     * 
     * Rec (f, body)  → Fix body
     * 
     * Nota: 'body' deve essere già una funzione con annotazioni corrette
     *       Il nome 'f' è documentativo (il binding è nel corpo della funzione)
     *)
    | reduce (Syntax.Rec (f, b), s) = SOME (Syntax.Fix b, s)
    | reduce (Syntax.RecV (f, b), s) = SOME (Syntax.FixV b, s)

    (* =========================================================================
     * VALUTAZIONE MULTI-STEP E CONTROLLO DIVERGENZA
     * ========================================================================= *)
    
    (* Riferimento mutabile: limite massimo di iterazioni
     * 
     * Scopo: Protezione contro divergenza infinita (loop, fixpoint non terminanti)
     * Default: 1000 passi di riduzione
     * 
     * Modificabile via set_max_iterations per:
     *   - Testing (valori più bassi per test veloci)
     *   - Computazioni complesse (valori più alti)
     *   - Demo didattiche (valori bassi per mostrare timeout)
     *)
    val max_evaluate_iterations = ref 1000

    (* Imposta limite massimo di iterazioni
     * 
     * Scopo: Configurazione del timeout per valutazione
     * 
     * Parametri:
     *   - n: Nuovo limite di iterazioni (deve essere > 0)
     * Restituisce: unit (modifica stato mutabile)
     *)
    fun set_max_iterations n = max_evaluate_iterations := n

    (* Valutazione iterativa con contatore decrescente
     * 
     * Scopo: Applicare reduce ripetutamente fino a raggiungere valore o timeout
     * 
     * Parametri:
     *   - (count, expr, store): Iterazioni rimanenti e configurazione corrente
     * Restituisce: (valore, store finale) se termina
     * Solleva: Fail se count raggiunge 0 prima di terminare
     * 
     * Comportamento:
     *   1. Se count = 0: solleva Fail con messaggio diagnostico
     *   2. Tenta reduce(e, s):
     *      - NONE: e è valore, termina con successo
     *      - SOME (e', s'): continua ricorsivamente con count-1
     * 
     * Terminazione:
     *   - Caso normale: reduce restituisce NONE (valore raggiunto)
     *   - Caso timeout: contatore esaurito (possibile divergenza)
     *   - Caso errore: reduce solleva Fail (errore runtime)
     *)
    fun evaluate_iter (0, e, s) = 
        raise Fail ("Runtime: superato il numero massimo di iterazioni (" ^ 
                    Int.toString (!max_evaluate_iterations) ^ 
                    ") nella valutazione (possibile divergenza). Espressione sospetta: " ^ 
                    PrintExpr.printexp e)
        | evaluate_iter (n, e, s) = (
            case reduce (e,s) of
                NONE => (e,s)
                | SOME (e', s') => evaluate_iter (n-1, e', s')
        )

    (* Valuta espressione a valore usando iterazioni small-step
     * 
     * Scopo: Entry point principale per valutazione completa small-step
     * 
     * Tipo: expr * store -> expr * store
     * 
     * Parametri:
     *   - (e, s): Espressione da valutare e store iniziale
     * Restituisce: (v, s') dove v è valore e s' è store finale
     * Solleva: Fail se timeout o errore runtime
     * 
     * Comportamento:
     *   Delega a evaluate_iter con limite configurato da max_evaluate_iterations.
     *   Applica reduce iterativamente fino a:
     *   - Successo: espressione diventa valore
     *   - Timeout: limite iterazioni superato
     *   - Errore: eccezione durante riduzione
     * 
     * Utilizzo:
     *   Funzione pubblica usata da REPL e test per valutazione completa.
     *)
    fun evaluate (e,s) = evaluate_iter (!max_evaluate_iterations, e, s)

    (* Esporta setter per configurazione *)
    val _ = set_max_iterations
end;
