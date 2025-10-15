(* =============================================================================
 * Scopo: Predicati e Operazioni sui Valori Runtime
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo fornisce utilità per lavorare con i valori runtime del linguaggio.
 * Definisce cosa costituisce un "valore" (espressione completamente valutata) e
 * fornisce funzioni per ispezionare e convertire valori.
 * 
 * ===== FUNZIONALITÀ PRINCIPALI =====
 *
 * 1. Predicato is_value:
 *    - Determina se un'espressione è un valore
 *    - Fondamentale per terminazione della valutazione
 *
 * 2. Conversione a Stringa (value_to_string):
 *    - Pretty-printing di valori per output
 *    - Formattazione leggibile
 *
 * 3. Estrazione Tipo Runtime (arg_type_of_value):
 *    - Determina il tipo di un valore a runtime
 *    - Usato per controlli di tipo dinamici e cast
 *    - Supporta checking di applicazioni funzione
 *
 * Valori del Linguaggio:
 *   - Integer n: numeri interi
 *   - Boolean b: valori booleani
 *   - Skip: unit value
 *   - Fn (x, t, e): closure (funzioni sono valori)
 *   - Record fields: record con tutti campi valutati
 * ============================================================================= *)

structure Values = struct
    
    (* Determina se un'espressione è un valore
     * 
     * Scopo: Predicato per identificare espressioni completamente valutate
     * 
     * Parametri:
     *   - expr: Espressione da controllare
     * Restituisce: true se expr è un valore, false altrimenti
     * 
     * Comportamento:
     *   - Integer, Boolean, Skip sono sempre valori
     *   - Fn (funzioni/lambda) sono valori (closure)
     *   - Record è valore solo se tutti i suoi campi sono valori
     *   - Tutto il resto non è valore (richiede ulteriore valutazione)
     * 
     * Utilizzo:
     *   Usato dai valutatori per determinare quando fermare la riduzione
     *)
    fun is_value (Syntax.Integer n) = true
        | is_value (Syntax.Boolean b) = true
        | is_value Syntax.Skip = true
        | is_value (Syntax.Fn (x, t, e)) = true  (* Le funzioni sono valori *)
        | is_value (Syntax.Record fields) = List.all (fn (_,e) => is_value e) fields
        | is_value (Syntax.Loc _) = true         (* Locazioni sono valori *)
        | is_value _ = false

    (* Converte un valore in stringa leggibile con tipo opzionale
     * 
     * Scopo: Pretty-printing di valori per output e debug
     * 
     * Parametri:
     *   - typeOpt: SOME tipo se disponibile (per mostrare signature completa), NONE altrimenti
     *   - value: Valore da convertire (deve essere is_value = true)
     * Restituisce: Rappresentazione stringa del valore
     * 
     * Comportamento:
     *   - Integer: conversione numerica standard
     *   - Boolean: "true" o "false"
     *   - Skip: "skip"
     *   - Fn: se typeOpt è SOME (Arrow (t1, t2)), mostra "<fn : t1 -> t2>",
     *         altrimenti mostra "<fn : param_type -> ...>"
     *   - Record: formato "{ field1 = val1, field2 = val2, ... }"
     *   - Altro: "<value>" (fallback generico)
     *)
    fun value_to_string_typed typeOpt (Syntax.Integer n) = Int.toString n
        | value_to_string_typed typeOpt (Syntax.Boolean b) = if b then "true" else "false"
        | value_to_string_typed typeOpt Syntax.Skip = "skip"
        | value_to_string_typed typeOpt (Syntax.Fn (x, t, _)) = 
            (case typeOpt of
                SOME (Types.Arrow (t1, t2)) => "<fn : " ^ PrintType.printtype t1 ^ " -> " ^ PrintType.printtype t2 ^ ">"
                | _ => "<fn : " ^ PrintType.printtype t ^ " -> ...>")
        | value_to_string_typed typeOpt (Syntax.Record fields) =
            let
                fun fld_to_str [] = ""
                    | fld_to_str ((l,v)::[]) = l ^ " = " ^ (value_to_string_typed NONE v)
                    | fld_to_str ((l,v)::rest) = l ^ " = " ^ (value_to_string_typed NONE v) ^ ", " ^ fld_to_str rest
            in
                "{ " ^ fld_to_str fields ^ " }"
            end
        | value_to_string_typed typeOpt (Syntax.Loc l) = l
        | value_to_string_typed typeOpt _ = "<value>"

    (* Versione senza tipo (per stampare valori non funzioni) *)
    fun value_to_string v = value_to_string_typed NONE v

    (* Estrae il tipo runtime di un valore
     * 
     * Scopo: Determinare il tipo di un valore a runtime per controlli dinamici
     *        e validazione di cast/applicazioni
     * 
     * Parametri:
     *   - value: Valore di cui estrarre il tipo
     * Restituisce: SOME tipo se estraibile, NONE altrimenti
     * 
     * Comportamento:
     *   - Integer -> SOME Types.int
     *   - Boolean -> SOME Types.bool
     *   - Skip -> SOME Types.unit
     *   - Fn (_, t, _) -> SOME t (tipo del parametro annotato)
     *   - Record fields -> SOME RecordType con tipi dei campi
     *   - Loc -> NONE (tipo non determinabile senza ambiente)
     *   - Altro -> NONE (tipo non determinabile)
     * 
     * Utilizzo:
     *   - Controlli runtime per applicazioni funzione
     *   - Validazione di cast e downcast
     *   - Type checking dinamico per operatori
     * 
     * Nota:
     *   Per funzioni, restituisce il tipo del parametro (non l'Arrow type completo)
     *   perché è sufficiente per i controlli runtime del linguaggio
     *)
    fun arg_type_of_value (Syntax.Integer _) = SOME Types.int
        | arg_type_of_value (Syntax.Boolean _) = SOME Types.bool
        | arg_type_of_value Syntax.Skip = SOME Types.unit
        | arg_type_of_value (Syntax.Fn (_, t, _)) = SOME t
        | arg_type_of_value (Syntax.Record fields) =
            (* Rappresenta il 'tipo' di un valore di record come RecordType con i tipi di argomento runtime annotati dei campi.
            Nota: viene utilizzato solo per verificare l'applicazione della funzione in cui i tipi di parametro sono semplici; 
            restituisce NONE se un campo ha un tipo di argomento sconosciuto. *)
            let fun gather [] acc = SOME (rev acc)
                | gather ((l,v)::rest) acc = (
                    case arg_type_of_value v of
                        SOME t => gather rest ((l, t)::acc)
                        | NONE => NONE
                )
            in
                (case gather fields [] of
                    SOME ts => SOME (Types.RecordType ts)
                    | NONE => NONE)
            end
        | arg_type_of_value (Syntax.Loc _) = NONE
        | arg_type_of_value _ = NONE
end;
