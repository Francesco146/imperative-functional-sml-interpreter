(* =============================================================================
 * Scopo: Pretty-Printing dello Store (Memoria)
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo fornisce funzioni per visualizzare lo store (stato della memoria)
 * in formato leggibile. Lo store viene ordinato alfabeticamente per leggibilità
 * prima della stampa.
 * 
 * ===== FUNZIONALITÀ PRINCIPALI =====
 *
 * 1. pairToStr:
 *    - Converte coppia (locazione, valore) in stringa
 *    - Formato: "location = value"
 *
 * 2. printstore:
 *    - Stampa intero store ordinato
 *    - Formato: "{ loc1 = val1, loc2 = val2, ... }"
 *    - Store vuoto: "{ }"
 *
 * 3. printconf:
 *    - Stampa configurazione (espressione, store)
 *    - Formato: "< expr , store >"
 *    - Usato per mostrare stato completo durante valutazione
 * ============================================================================= *)

load "Listsort";

structure PrintStore = struct
    
    (* Converte coppia (locazione, valore) in stringa
     * 
     * Scopo: Formattazione di singolo binding dello store
     * 
     * Parametri:
     *   - (l, n): Coppia (locazione, valore)
     * Restituisce: Stringa "location = value"
     *)
    fun pairToStr (l,n) = l ^ " = " ^ Int.toString n

    (* Stampa lo store in formato leggibile
     * 
     * Scopo: Visualizzare stato della memoria con locazioni ordinate
     * 
     * Parametri:
     *   - pairs: Lista di coppie (locazione, valore)
     * Restituisce: Stringa formattata dello store
     * 
     * Comportamento:
     *   - Ordina le coppie alfabeticamente per locazione
     *   - Formatta come "{ loc1 = val1, loc2 = val2, ... }"
     *   - Store vuoto viene stampato come "{ }"
     *   - L'ordinamento migliora la leggibilità e consistenza dell'output
     *)
    fun printstore pairs =
        let
            val pairs' = Listsort.sort(fn ((l,n), (l', n')) => String.compare(l, l')) pairs
            fun join [] = ""
            | join [x] = pairToStr x
            | join (x::xs) = pairToStr x ^ ", " ^ join xs
        in
            case pairs' of
                [] => "{ }"
                | _  => "{ " ^ join pairs' ^ " }"
        end;

    (* Stampa configurazione (espressione e store)
     * 
     * Scopo: Visualizzare stato completo della computazione
     * 
     * Parametri:
     *   - (e, s): Coppia (espressione corrente, store corrente)
     * Restituisce: Stringa "< expr , store >"
     * 
     * Comportamento:
     *   Formato standard per mostrare snapshot della valutazione
     *   Usato principalmente per debugging e trace di esecuzione
     *)
    fun printconf(e,s) = "< " ^ (PrintExpr.printexp e) ^ " , " ^ (printstore s) ^ ">";
end;
