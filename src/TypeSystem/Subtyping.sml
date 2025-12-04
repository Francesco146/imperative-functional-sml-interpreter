(* =============================================================================
 * Scopo: Sistema di Sottotipi (Subtyping)
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo implementa la relazione di sottotipo per il sistema di tipi
 * del linguaggio. Supporta sottotipizzazione strutturale per record e
 * sottotipizzazione per funzioni con controvarianza negli argomenti e
 * covarianza nei risultati.
 * 
 * ===== FUNZIONALITÀ PRINCIPALI =====
 *
 * 1. Relazione di Sottotipo (subtype):
 *    - Riflessiva: ogni tipo è sottotipo di se stesso
 *    - Transitiva: se T1 <: T2 e T2 <: T3 allora T1 <: T3
 *
 * 2. Sottotipizzazione Record (Width/Depth/Permutation):
 *    - Width: record con più campi <: record con meno campi
 *    - Depth: sottotipizzazione ricorsiva sui tipi dei campi
 *    - Permutation: l'ordine dei campi non conta
 *
 * 3. Sottotipizzazione Funzioni (Controvarianza/Covarianza):
 *    - T1' -> T2' <: T1 -> T2 se:
 *      * T1 <: T1' (controvarianza argomenti)
 *      * T2' <: T2 (covarianza risultati)
 * 
 * Proprietà:
 *   - Soundness: la sottotipizzazione preserva safety del tipo
 *   - Completeness: riconosce tutte le relazioni valide
 * ============================================================================= *)

structure Subtyping = struct
    
    (* =========================================================================
     * ESERCIZIO: Verifica relazione di sottotipo tra due tipi
     * =========================================================================
     * 
     * Scopo: Determinare se t1 è sottotipo di t2 (notazione: t1 <: t2)
     * 
     * Parametri:
     *   - t1: Potenziale sottotipo
     *   - t2: Potenziale supertipo
     * Restituisce: true se t1 <: t2, false altrimenti
     * 
     * Regole da implementare:
     * 
     * 1. RIFLESSIVITÀ: t <: t per ogni tipo t
     *    Suggerimento: if t1 = t2 then true
     * 
     * 2. TIPI BASE: int <: int, bool <: bool, unit <: unit
     *    (gestito dalla riflessività)
     * 
     * 3. FUNZIONI (Arrow): T1' -> T2' <: T1 -> T2 se:
     *    - T1 <: T1' (CONTROVARIANZA sugli argomenti - nota l'inversione!)
     *    - T2' <: T2 (COVARIANZA sui risultati)
     *    
     *    Esempio: (Animal -> Cat) <: (Cat -> Animal)
     *    Perché? Una funzione che accetta qualsiasi Animal e restituisce Cat
     *    può essere usata dove ci si aspetta una che accetta Cat e restituisce Animal.
     * 
     * 4. RECORD: {l1:T1, ..., ln:Tn, ...} <: {l1:T1', ..., lm:Tm'}  se:
     *    - Width subtyping: n >= m (il sottotipo può avere PIÙ campi)
     *    - Depth subtyping: per ogni campo li nel supertipo, Ti <: Ti'
     *    - Permutation: l'ordine dei campi non conta
     *    
     *    Esempio: {x:int, y:int, z:int} <: {x:int, y:int}
     *    Perché? Un record con più campi può essere usato dove ne servono meno.
     * 
     * Suggerimenti per l'implementazione:
     *   - Prima controlla la riflessività (t1 = t2)
     *   - Poi pattern match sui tipi:
     *     * (Types.int, Types.int) => true
     *     * (Types.bool, Types.bool) => true
     *     * (Types.unit, Types.unit) => true
     *     * (Types.Arrow(a1,r1), Types.Arrow(a2,r2)) => 
     *         subtype a2 a1 andalso subtype r1 r2  (nota inversione!)
     *     * (Types.RecordType f1, Types.RecordType f2) => 
     *         per ogni (l,t2) in f2, esiste (l,t1) in f1 con subtype t1 t2
     *     * (_, _) => false
     *)
    fun subtype t1 t2 =
        raise Fail "TODO: Implementare relazione di sottotipo"
end;
