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
    
    (* Verifica relazione di sottotipo tra due tipi
     * 
     * Scopo: Determinare se t1 è sottotipo di t2 (notazione: t1 <: t2)
     * 
     * Parametri:
     *   - t1: Potenziale sottotipo
     *   - t2: Potenziale supertipo
     * Restituisce: true se t1 <: t2, false altrimenti
     * 
     * Comportamento:
     *   - Tipi base: sottotipi solo di se stessi
     *   - Arrow: controvarianza parametri, covarianza risultati
     *   - Record: width/depth/permutation subtyping
     *   - Riflessiva: t <: t per ogni t
     *   - Transitiva: implementata ricorsivamente
     *)
    fun subtype t1 t2 =
            (* Helper: cerca tipo di un campo per etichetta in lista campi record *)
            let fun find_type [] lab = NONE
                    | find_type ((l,t)::rest) lab = if l = lab then SOME t else find_type rest lab
                    (* Per la sottotipizzazione dei record seguiamo le regole width/depth/perm:
                        un tipo record R1 è sottotipo di R2 se R1 contiene almeno tutti i campi richiesti da R2
                        (regola di "width") e, per ogni campo richiesto, il tipo del campo in R1 è sottotipo del tipo
                        corrispondente in R2 (regola di "depth"). L'ordine delle etichette non è rilevante perché
                        confrontiamo i campi per etichetta (permutazione). In pratica: un record "più ricco"
                        (con più campi) è considerato sottotipo di uno "più povero" se soddisfa i campi richiesti.
                    *)
                fun record_depth_width_covariant fields1 fields2 =
                    let fun check [] = true
                        | check ((l,t2)::rest) = (
                            case find_type fields1 l of
                                SOME t1 => (subtype t1 t2) andalso check rest
                                | NONE => false)
                    in check fields2 end
                fun rec_sub f1 f2 = record_depth_width_covariant f1 f2
                (* uguaglianza strutturale per i tipi, tranne che utilizziamo il sottotipo in modo ricorsivo *)
                fun aux (Types.int, Types.int) = true
                    | aux (Types.bool, Types.bool) = true
                    | aux (Types.unit, Types.unit) = true
                    | aux (Types.Arrow(t1a, t1r), Types.Arrow(t2a, t2r)) = (subtype t2a t1a) andalso (subtype t1r t2r)
                    | aux (Types.RecordType f1, Types.RecordType f2) = rec_sub f1 f2
                    | aux (_, _) = false
            in
                if t1 = t2 then true
                else aux (t1, t2)
            end
end;
