(* =============================================================================
 * Scopo: Generazione di Nomi Variabili Freschi
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo fornisce utilità per generare nomi di variabili univoci (freschi)
 * necessari per alpha-conversion e per evitare cattura di variabili durante la
 * sostituzione. È fondamentale per mantenere la correttezza semantica nelle
 * operazioni di binding e sostituzione.
 * 
 * ===== FUNZIONALITÀ PRINCIPALI =====
 *
 * 1. Contatore Globale:
 *    - Mantiene uno stato condiviso per garantire unicità
 *    - Incrementato ad ogni chiamata
 *
 * 2. Generazione Nomi:
 *    - Combina base name con contatore
 *    - Formato: "base_n" dove n è il valore del contatore
 *
 * Utilizzo Tipico:
 * - Alpha-conversion nelle lambda
 * - Generazione wrapper nei fixpoint
 * - Rinominazione per evitare cattura di variabili
 * ============================================================================= *)

structure Fresh = struct
    (* Contatore globale per generare nomi univoci
     * Tipo: int ref (referenza mutabile a intero)
     *)
    val fresh_counter = ref 0

    (* Genera un nome di variabile fresco basato su un prefisso
     * 
     * Scopo: Creare nomi di variabili univoci per alpha-conversion
     * 
     * Parametri:
     *   - base: Stringa base per il nome (es. "x", "_temp")
     * Restituisce: Stringa nel formato "base_n" dove n è univoco
     * 
     * Comportamento:
     *   - Incrementa il contatore globale
     *   - Concatena base con underscore e numero
     *   - Garantisce che ogni chiamata produca un nome diverso
     * 
     * Esempi:
     *   fresh_name "x" -> "x_1"
     *   fresh_name "x" -> "x_2"
     *   fresh_name "temp" -> "temp_3"
     *)
    fun fresh_name base = (
            fresh_counter := !fresh_counter + 1;
            base ^ "_" ^ Int.toString(!fresh_counter)
    );
end;
