(* ============================================================================
 *  Controllo Divergenza - Protezione contro Loop Infiniti
 *  ============================================================================
 *  
 *  SCOPO: Fornire un meccanismo condiviso per limitare le iterazioni nei valutatori
 *  
 *  Questo modulo fornisce:
 *  1. Limiti di iterazione configurabili per semantica
 *  2. Contatori separati per SmallStep, BigStepCBV, BigStepCBN
 *  3. Funzioni di guardia per prevenire divergenza infinita
 *  
 *  UTILIZZO:
 *  - SmallStep: Usa il guard nel ciclo evaluate_iter
 *  - BigStepCBV: Usa il guard per ricorsione profonda (While, Fix, ecc.)
 *  - BigStepCBN: Usa il guard per ricorsione profonda (While, Fix, ecc.)
 *  - Tests: Configura limiti specifici per dimostrare comportamenti divergenti
 *  
 *  DESIGN:
 *  - Separazione dei limiti: ogni semantica ha il suo limite indipendente
 *  - Stato mutabile: ref per permettere configurazione runtime
============================================================================ *)

structure DivergenceGuard = struct
    (* =========================================================================
     * LIMITI DI ITERAZIONE PER SEMANTICA
     * ========================================================================= *)
    
    (* Limite iterazioni per SmallStep (semantica small-step)
     * Default: 1000 passi di riduzione
     *)
    val max_smallstep_iterations = ref 1000
    
    (* Limite iterazioni per BigStepCBV (semantica big-step call-by-value)
     * Default: 1000 chiamate ricorsive
     *)
    val max_bigstep_cbv_iterations = ref 1000
    
    (* Limite iterazioni per BigStepCBN (semantica big-step call-by-name)
     * Default: 1000 chiamate ricorsive
     *)
    val max_bigstep_cbn_iterations = ref 1000
    
    (* =========================================================================
     * FUNZIONI DI CONFIGURAZIONE
     * ========================================================================= *)
    
    (* Imposta limite per SmallStep
     * 
     * Parametri:
     *   - n: Nuovo limite di iterazioni (deve essere > 0)
     * Restituisce: unit (modifica stato mutabile)
     *)
    fun set_smallstep_max n = max_smallstep_iterations := n
    
    (* Imposta limite per BigStepCBV
     * 
     * Parametri:
     *   - n: Nuovo limite di iterazioni (deve essere > 0)
     * Restituisce: unit (modifica stato mutabile)
     *)
    fun set_bigstep_cbv_max n = max_bigstep_cbv_iterations := n
    
    (* Imposta limite per BigStepCBN
     * 
     * Parametri:
     *   - n: Nuovo limite di iterazioni (deve essere > 0)
     * Restituisce: unit (modifica stato mutabile)
     *)
    fun set_bigstep_cbn_max n = max_bigstep_cbn_iterations := n
    
    (* Imposta limite per tutte le semantiche contemporaneamente
     * 
     * Parametri:
     *   - n: Nuovo limite di iterazioni (deve essere > 0)
     * Restituisce: unit (modifica stato mutabile)
     *)
    fun set_all_max n = (
        max_smallstep_iterations := n;
        max_bigstep_cbv_iterations := n;
        max_bigstep_cbn_iterations := n
    )
    
    (* =========================================================================
     * FUNZIONI DI GUARDIA
     * ========================================================================= *)
    
    (* Controlla se il contatore ha raggiunto zero e solleva eccezione se necessario
     * 
     * Parametri:
     *   - count: Iterazioni rimanenti
     *   - semantic_name: Nome della semantica (per messaggi diagnostici)
     *   - max_value: Valore massimo configurato
     *   - expr: Espressione corrente (per diagnostica)
     * 
     * Solleva: Fail se count = 0
     * Restituisce: unit se count > 0
     *)
    fun check_iteration_limit (count, semantic_name, max_value, expr) =
        if count <= 0 then
            raise Fail ("Runtime: superato il numero massimo di iterazioni (" ^ 
                       Int.toString max_value ^ 
                       ") in " ^ semantic_name ^ 
                       " (possibile divergenza). Espressione sospetta: " ^ 
                       PrintExpr.printexp expr)
        else ()
    
    (* Ottiene il limite corrente per SmallStep *)
    fun get_smallstep_max () = !max_smallstep_iterations
    
    (* Ottiene il limite corrente per BigStepCBV *)
    fun get_bigstep_cbv_max () = !max_bigstep_cbv_iterations
    
    (* Ottiene il limite corrente per BigStepCBN *)
    fun get_bigstep_cbn_max () = !max_bigstep_cbn_iterations
    
end;
