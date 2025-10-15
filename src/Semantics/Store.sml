(* =============================================================================
 * Scopo: Operazioni sullo Store - Lookup e Update di Locazioni di Memoria
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo implementa lo store (memoria) come una lista associativa di
 * coppie (locazione, valore). Fornisce operazioni per cercare e aggiornare
 * valori memorizzati, fondamentali per la semantica imperativa del linguaggio.
 * 
 * ===== FUNZIONALITÀ PRINCIPALI =====
 *
 * 1. Lookup (lookup):
 *    - Ricerca di valori per locazione
 *    - Restituisce OPTION type per gestire assenze
 *
 * 2. Update (update):
 *    - Aggiornamento funzionale (non distruttivo) dello store
 *    - Restituisce nuovo store con valore modificato
 *    - Preserva immutabilità
 *
 * Rappresentazione:
 *   Store = (string * Syntax.expr) list
 *   - string: nome della locazione (identificatore della locazione)
 *   - Syntax.expr: valore runtime memorizzato (deve essere un valore, ex: Integer, Boolean, Skip, Fn, Record, o anche Deref/locazioni se necessario)
 * ============================================================================= *)

structure Store = struct
    
    (* Cerca una locazione nello store
     * 
     * Scopo: Recuperare il valore associato a una locazione
     * 
     * Parametri:
     *   - store: Lista di coppie (locazione, valore)
     *   - l: Locazione da cercare (string)
     * Restituisce: SOME n se trovato, NONE altrimenti
     * 
     * Comportamento:
     *   - Ricerca lineare attraverso lo store
     *   - Prima occorrenza trovata viene restituita
     *   - Complessità: O(n) dove n è la dimensione dello store
     *)
    fun lookup ( [], l ) = NONE
        | lookup ( (l',v')::pairs, l) =
            if l = l' then
                SOME v'
            else
                lookup (pairs,l)

    (* Funzione ausiliaria per update con accumulatore
     * 
     * Scopo: Implementazione ricorsiva di aggiornamento con accumulatore front
     * 
     * Parametri:
     *   - front: Elementi già processati (accumulatore)
     *   - rest: Elementi rimanenti da processare
     *   - (l,n): Coppia (locazione, nuovo valore) da aggiornare
     * Restituisce: SOME store aggiornato se locazione trovata, NONE altrimenti
     * 
     * Comportamento:
     *   - Accumula elementi in front fino a trovare la locazione
     *   - Quando trovata, ricostruisce store con nuovo valore
     *   - Preserva ordine originale degli elementi
     *)
    fun update' front [] (l,v) = NONE
        | update' front ((l',v')::pairs) (l,v) =
            if l = l' then
                SOME(front @ ((l,v)::pairs) )
            else
                update' ((l',v')::front) pairs (l,v)

    (* Aggiorna una locazione nello store
     * 
     * Scopo: Creare nuovo store con valore aggiornato per una locazione
     * 
     * Parametri:
     *   - s: Store corrente
     *   - (l,n): Coppia (locazione, nuovo valore)
     * Restituisce: SOME store aggiornato se locazione esiste, NONE altrimenti
     * 
     * Comportamento:
     *   - Update funzionale: non modifica lo store originale
     *   - Cerca la locazione e crea nuovo store con valore sostituito
     *   - Se locazione non esiste, restituisce NONE
     * 
     * Nota:
     *   L'aggiornamento è funzionale, non imperativo. Lo store originale
     *   rimane immutato, viene creato un nuovo store.
     *)
    fun update (s, (l,v)) = update' [] s (l,v)
end;
