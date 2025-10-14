(* =============================================================================
 * Scopo: Utilità condivise per costrutti fixpoint
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo fornisce utilità comuni usate dai costrutti fixpoint (Fix, FixV,
 * Rec, RecV) attraverso tutte le strategie di valutazione. La semantica di riduzione
 * effettiva dei fixpoint rimane nei valutatori perché differisce fondamentalmente tra
 * le strategie call-by-name e call-by-value.
 * 
 * ===== FUNZIONALITÀ PRINCIPALI =====
 *
 * 1. Estrazione dei Tipi (extract_arrow_types):
 *  - I costrutti fixpoint richiedono tipi di funzione (arrow types)
 *
 * 2. Validazione dell'Espressione (validate_fixpoint_expr):
 *  - I costrutti fixpoint richiedono che l'espressione interna sia una funzione
 *
 * 3. Generazione di Variabili (generate_wrapper_var):
 *    - Sono necessari nomi di variabili freschi per i binding ricorsivi
 *    - La logica di generazione è indipendente dalla strategia
 *    - Garantisce unicità usando il modulo Fresh
 * ============================================================================= *)

structure Fixpoint = struct
    (* Genera funzione wrapper per costrutti fixpoint
    * 
    * Scopo: Creare la funzione wrapper λz. (fix_construct e) z
    * Questo è il pattern comune usato sia da Fix che FixV nella semantica CBV
    * 
    * Parametri:
    *   - fix_expr: L'espressione fixpoint da wrappare (Fix e o FixV e)
    *   - param_type: Il tipo di parametro per la funzione wrapper
    * Restituisce: Fn (z, param_type, App (fix_expr, Var z))
    *)
    fun create_fixpoint_wrapper fix_expr param_type =
        let 
            val z = Fresh.fresh_name "_x"
        in 
            Syntax.Fn (z, param_type, Syntax.App (fix_expr, Syntax.Var z))
        end

    (* Estrai il tipo di parametro dal corpo della funzione per la generazione del wrapper
    * 
    * Scopo: Determinare il tipo di parametro corretto per il wrapper fixpoint
    * Prova a usare il tipo di parametro della funzione interna se disponibile (più specifico),
    * altrimenti ricade sul tipo di argomento dell'arrow type esterno.
    * 
    * Parametri:
    *   - body: Il corpo della funzione (può essere un'altra Fn)
    *   - fallback_type: Il tipo di fallback dall'Arrow type esterno
    * Restituisce: Il tipo di parametro da usare per il wrapper
    *)
    fun extract_wrapper_param_type (Syntax.Fn (_, inner_param_type, _)) _ = inner_param_type
    | extract_wrapper_param_type _ fallback_type = fallback_type
end
