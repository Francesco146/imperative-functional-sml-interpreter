(* 
 * Modulo Records
 * 
 * Scopo: Utilità condivise per costruzione, ricerca e proiezione di record.
 * Questo modulo consolida la logica di valutazione dei record che è semanticamente identica
 * attraverso tutte le strategie di valutazione (SmallStep, BigStepCBV, BigStepCBN).
 *
 * Caratteristiche Principali:
 * - Valutazione dei campi indipendente dalla strategia (prende il valutatore come parametro)
 * - Ricerca dei campi centralizzata con messaggi di errore dettagliati
 * - Controllo dei valori per la completezza della riduzione
 *
 * Valore Educativo:
 * La semantica dei record è la stessa attraverso le strategie - solo l'ordine di valutazione
 * dei campi differisce in base alla strategia. Questo modulo cattura la semantica comune
 * permettendo alle strategie di specificare il loro approccio di valutazione.
 *)

structure Records = struct

(* 
 * eval_fields: Valuta i campi del record usando la funzione di valutazione fornita
 *
 * Parametri:
 *   eval_fn: Funzione di valutazione (expr * 'store) -> (expr * 'store)
 *   fields: Lista di coppie (etichetta, espressione) (etichetta è una stringa)
 *   store: Stato iniziale dello store
 *
 * Restituisce: (Record con campi valutati, store finale)
 *
 * Comportamento:
 *   - Valuta i campi da sinistra a destra usando il valutatore fornito
 *   - Passa lo store attraverso ogni valutazione di campo
 *   - Restituisce un valore Record con tutti i campi valutati
 *
 * Store Polimorfico:
 *   Il parametro di tipo 'store permette a questo di funzionare con qualsiasi rappresentazione dello store,
 *   rendendolo indipendente dalla strategia.
 *)
fun eval_fields (eval_fn : (Syntax.expr * 'store) -> (Syntax.expr * 'store)) 
                (fields : (string * Syntax.expr) list) 
                (store : 'store) : (Syntax.expr * 'store) =
    let
        (* Funzione ausiliaria per valutare i campi da sinistra a destra *)
        fun eval_field_list [] s acc = (Syntax.Record (List.rev acc), s)
          | eval_field_list ((lbl, e)::rest) s acc =
            let
                val (v, s') = eval_fn (e, s)
            in
                eval_field_list rest s' ((lbl, v)::acc)
            end
    in
        eval_field_list fields store []
    end

(*
 * find_field: Cerca un campo per etichetta in una lista di campi
 *
 * Parametri:
 *   label: Etichetta del campo da cercare (stringa)
 *   fields: Lista di coppie (etichetta, espressione)
 *
 * Restituisce: SOME valore se trovato, NONE altrimenti
 *
 * Comportamento:
 *   - Ricerca lineare attraverso la lista dei campi
 *   - Restituisce la prima etichetta corrispondente (le etichette dovrebbero essere uniche nei record ben formati)
 *)
fun find_field (lbl : string) (fields : (string * Syntax.expr) list) : Syntax.expr option =
    case List.find (fn (l, _) => l = lbl) fields of
        SOME (_, e) => SOME e
      | NONE => NONE

(*
 * lookup_field: Trova il campo per etichetta o solleva un errore
 *
 * Parametri:
 *   label: Etichetta del campo da cercare (stringa)
 *   fields: Lista di coppie (etichetta, espressione)
 *
 * Restituisce: Valore del campo
 * Solleva: Fail con messaggio di errore dettagliato se il campo non è trovato
 *
 * Formato Messaggio di Errore:
 *   "Field not found: '<label>' in record with fields: {<field1>, <field2>, ...}"
 *)
fun lookup_field (lbl : string) (fields : (string * Syntax.expr) list) : Syntax.expr =
    case find_field lbl fields of
        SOME e => e
      | NONE => 
        let
            val available_fields = String.concatWith ", " (List.map #1 fields)
            val error_msg = "Campo non trovato: '" ^ lbl ^ 
                          "' nel record con campi: {" ^ available_fields ^ "}"
        in
            raise Fail error_msg
        end

(*
 * all_fields_values: Controlla se tutti i campi in un record sono valori
 *
 * Parametri:
 *   fields: Lista di coppie (etichetta, espressione) (etichetta è una stringa)
 *
 * Restituisce: true se tutte le espressioni dei campi sono valori, false altrimenti
 *
 * Scopo:
 *   Usato da SmallStep per determinare se un Record è completamente ridotto.
 *   Un Record è un valore solo quando tutti i suoi campi sono valori.
 *)
fun all_fields_values (fields : (string * Syntax.expr) list) : bool =
    List.all (fn (_, e) => Values.is_value e) fields

end (* structure Records *)
