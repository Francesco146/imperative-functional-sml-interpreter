(* ============================================================================
 *  Nucleo di Valutazione Condiviso - Utilità di Valutazione Comuni
 *  ============================================================================
 *  
 *  SCOPO: Utilità di valutazione indipendenti dalla strategia condivise tra i valutatori
 *  
 *  Questo modulo contiene logica di valutazione che è:
 *  1. Semanticamente identica attraverso le strategie
 *  2. Abbastanza complessa da giustificare la condivisione
 *  3. Non operazioni a livello di valore (quelle vanno in altri moduli Operations/)
 *  
 *  UTILITÀ CORRENTI:
 *  - eval_await: Valutazione await di ordine superiore con protezione timeout
 *  
 *  USO:
 *  - BigStepCBV: Usa eval_await per il costrutto Await
 *  - BigStepCBN: Usa eval_await per il costrutto Await
 *  - SmallStep: Usa valutazione await inline (semantica diversa)
============================================================================ *)

structure SharedEvaluationCore = struct
    (* Funzione ausiliaria per implementare l'attesa attiva per Await, condivisa
     *  da entrambi i valutatori big-step (CBV e CBN). Accetta un valutatore generico
     *  come parametro per supportare diverse strategie di valutazione.
     *  
     *  Parametri:
     *  - cond: Condizione da valutare (espressione booleana)
     *  - body: Corpo protetto da eseguire quando la condizione è vera
     *  - s: Store iniziale
     *  - evaluator: Funzione di valutazione (eval' o eval'_cbn)
     *  
     *  Restituisce: (result_expr, final_store)
     *  
     *  Comportamento:
     *  - Valuta la condizione ripetutamente finché non diventa true
     *  - Quando true, valuta il corpo protetto atomicamente
     *  - Implementa timeout dopo max_iterations per evitare divergenza
    *)
    fun eval_await (cond, body, s, evaluator) =
        let
            fun eval_cond (e, st) = evaluator (e, st)
        in
            let
                val (v1, s1) = eval_cond (cond, s)
            in
                case v1 of
                    Syntax.Boolean true => evaluator (body, s1)
                    | Syntax.Boolean false =>
                    (* Nota: in una vera semantica big step, dovremmo divergere qui, 
                       ma per praticità, limitiamo le iterazioni *)
                        let
                            val max_iterations = 100
                            fun try_await (0, state) = 
                                (Colors.println_colored Colors.yellow "⚠️  Await timeout: raggiunto limite massimo di tentativi"; 
                                 (Syntax.Skip, state))
                                | try_await (n, state) =
                                    let
                                        val (v, state') = eval_cond (cond, state)
                                    in
                                        case v of
                                            Syntax.Boolean true => evaluator (body, state')
                                            | Syntax.Boolean false => try_await (n-1, state')
                                            | _ => raise Fail ("La guardia dell'await deve essere booleana: " ^ PrintExpr.printexp v)
                                    end
                        in try_await (max_iterations, s1) end
                    | _ => raise Fail ("La guardia dell'await deve essere booleana: " ^ PrintExpr.printexp v1)
            end
        end
end;
