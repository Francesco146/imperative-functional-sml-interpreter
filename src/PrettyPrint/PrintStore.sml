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
    
    (* Converte coppia (locazione, valore) in stringa con funzione lookup tipo
     * 
     * Scopo: Formattazione di singolo binding dello store
     * 
     * Parametri:
     *   - lookupType: Funzione per cercare tipo di una locazione (NONE se non disponibile)
     *   - (l, v): Coppia (locazione, valore espressione)
     * Restituisce: Stringa "location = value"
     *)
    fun pairToStrTyped NONE (l, v) = l ^ " = " ^ (Values.value_to_string v)
        | pairToStrTyped (SOME lookupType) (l, v) =
            let
                val typeOpt = lookupType l
            in
                l ^ " = " ^ (Values.value_to_string_typed typeOpt v)
            end

    (* Versione semplificata senza tipo (per compatibilità) *)
    fun pairToStr (l, v) = pairToStrTyped NONE (l, v)

    (* Stampa lo store in formato leggibile con tipi opzionali
     * 
     * Scopo: Visualizzare stato della memoria con locazioni ordinate
     * 
     * Parametri:
     *   - lookupType: Funzione per cercare tipo di una locazione (NONE se non disponibile)
     *   - pairs: Lista di coppie (locazione, valore espressione)
     * Restituisce: Stringa formattata dello store
     * 
     * Comportamento:
     *   - Ordina le coppie alfabeticamente per locazione
     *   - Formatta come "{ loc1 = val1, loc2 = val2, ... }"
     *   - Store vuoto viene stampato come "{ }"
     *   - Se lookupType è SOME, mostra signature complete per funzioni
     *)
    fun printstore_typed lookupType pairs =
        let
            val pairs' = Listsort.sort(fn ((l,_), (l', _)) => String.compare(l, l')) pairs
            fun join [] = ""
            | join [x] = pairToStrTyped lookupType x
            | join (x::xs) = pairToStrTyped lookupType x ^ ", " ^ join xs
        in
            case pairs' of
                [] => "{ }"
                | _  => "{ " ^ join pairs' ^ " }"
        end

    (* Versione senza tipo (per stampare valori non funzioni) *)
    fun printstore pairs = printstore_typed NONE pairs

    (* Stampa configurazione (espressione e store)
     * 
     * Scopo: Visualizzare stato completo della computazione
     * 
     * Parametri:
     *   - lookupType: NONE o SOME lookupFn dove lookupFn : loc -> SOME type | NONE
     *   - (e, s): Coppia (espressione corrente, store corrente)
     * Restituisce: Stringa "< expr , store >"
     * 
     * Comportamento:
     *   Formato standard per mostrare snapshot della valutazione
     *)
    fun printconf_typed lookupType (e,s) = "< " ^ (PrintExpr.printexp e) ^ " , " ^ (printstore_typed lookupType s) ^ ">";
    
    (* Versione senza tipo (per compatibilità) *)
    fun printconf(e,s) = printconf_typed NONE (e,s);
end;
