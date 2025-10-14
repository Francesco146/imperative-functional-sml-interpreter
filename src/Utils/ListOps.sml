(* =============================================================================
 * Scopo: Operazioni Utility sulle Liste
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo fornisce operazioni aggiuntive sulle liste utilizzate
 * frequentemente nelle operazioni di sostituzione e manipolazione delle
 * variabili libere. Implementa operazioni insiemistiche e di ricerca su liste.
 * 
 * ===== FUNZIONALITÀ PRINCIPALI =====
 *
 * 1. Membership (list_mem):
 *    - Verifica presenza elemento in lista
 *    - Ricerca lineare
 *
 * 2. Union (list_union):
 *    - Unione insiemistica di due liste
 *    - Rimuove duplicati
 *
 * 3. Remove (list_remove):
 *    - Rimozione di tutte le occorrenze di un elemento
 *    - Preserva ordine degli elementi rimanenti
 * ============================================================================= *)

structure ListOps = struct
    
    (* Verifica se un elemento è membro di una lista
     * 
     * Scopo: Controllo di membership per operazioni insiemistiche
     * 
     * Parametri:
     *   - x: Elemento da cercare
     *   - list: Lista in cui cercare
     * Restituisce: true se x è presente nella lista, false altrimenti
     * 
     * Comportamento:
     *   - Ricerca lineare attraverso la lista
     *   - Usa uguaglianza polimorfica (=)
     *   - Complessità: O(n) dove n è la lunghezza della lista
     *)
    fun list_mem x [] = false
        | list_mem x (h::t) = (h = x) orelse list_mem x t

    (* Unione di due liste senza duplicati
     * 
     * Scopo: Combinare due liste rimuovendo elementi duplicati
     * 
     * Parametri:
     *   - l1: Prima lista
     *   - l2: Seconda lista
     * Restituisce: Lista contenente tutti gli elementi di l1 e l2 senza duplicati
     * 
     * Comportamento:
     *   - Parte da l2 come accumulatore
     *   - Aggiunge elementi di l1 solo se non già presenti
     *   - L'ordine degli elementi può essere modificato
     * 
     * Nota: Usata per calcolare l'unione di insiemi di variabili libere
     *)
    fun list_union l1 l2 =
            let
                    fun aux [] acc = acc
                        | aux (x::xs) acc = if list_mem x acc then aux xs acc else aux xs (x::acc)
            in aux l1 l2 end

    (* Rimuove tutte le occorrenze di un elemento da una lista
     * 
     * Scopo: Eliminare tutte le istanze di un elemento specifico
     * 
     * Parametri:
     *   - x: Elemento da rimuovere
     *   - list: Lista da cui rimuovere l'elemento
     * Restituisce: Nuova lista senza alcuna occorrenza di x
     * 
     * Comportamento:
     *   - Preserva l'ordine degli elementi rimanenti
     *   - Rimuove tutte le occorrenze, non solo la prima
     *   - Se x non è presente, restituisce una copia della lista
     * 
     * Nota: Usata per rimuovere variabili vincolate dagli insiemi di variabili libere
     *)
    fun list_remove x [] = []
        | list_remove x (y::ys) = if x = y then list_remove x ys else y::(list_remove x ys);

end;
