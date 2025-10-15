(* =============================================================================
 * Scopo: Pretty-Printing di Tipi
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo fornisce funzioni per convertire tipi in stringhe leggibili.
 * Usato per messaggi di errore del type checker, output di debug e
 * visualizzazione di tipi nel REPL.
 * 
 * ===== FUNZIONALITÀ PRINCIPALI =====
 *
 * 1. type_name:
 *    - Converte tipo in nome leggibile
 *    - Formato conciso per messaggi
 *
 * 2. type_to_string:
 *    - Conversione dettagliata di tipi
 *    - Equivalente a type_name (alias)
 *
 * 3. printtype:
 *    - Alias per type_to_string
 *    - Usato per consistenza con PrintExpr
 * 
 * Formati:
 *   - Tipi base: "int", "bool", "unit"
 *   - Arrow: "T1 -> T2"
 *   - Record: "{ field1 : T1, field2 : T2, ... }"
 * ============================================================================= *)

structure PrintType = struct
    
    (* Converte tipo in nome leggibile
     * 
     * Scopo: Rappresentazione concisa di tipi per messaggi e output
     * 
     * Parametri:
     *   - type: Tipo da convertire
     * Restituisce: Stringa rappresentante il tipo
     * 
     * Comportamento:
     *   - Tipi base: nomi semplici
     *   - Arrow: notazione infissa con ->
     *   - Record: formato con graffe e campi separati da virgole
     *)
    fun type_name Types.int = "int"
        | type_name Types.bool = "bool"
        | type_name Types.unit = "unit"
        | type_name (Types.Arrow (t1, t2)) = type_name t1 ^ " -> " ^ (type_name t2)
        | type_name (Types.RecordType fields) =
            let
                fun fld_to_str [] = ""
                | fld_to_str ((l,t)::[]) = l ^ " : " ^ (type_name t)
                | fld_to_str ((l,t)::rest) = l ^ " : " ^ (type_name t) ^ ", " ^ fld_to_str rest
            in
                "{ " ^ fld_to_str fields ^ " }"
            end
        | type_name (Types.Ref t) = "ref " ^ (type_name t)

    (* Helper: converti un type_L1 in una stringa leggibile *)
    fun type_to_string Types.int = "int"
        | type_to_string Types.bool = "bool"
        | type_to_string Types.unit = "unit"
        | type_to_string (Types.Arrow (t1, t2)) = (type_to_string t1) ^ " -> " ^ (type_to_string t2)
        | type_to_string (Types.RecordType fields) =
            let
                fun fld_str [] = ""
                | fld_str ((l,t)::[]) = l ^ " : " ^ (type_to_string t)
                | fld_str ((l,t)::rest) = l ^ " : " ^ (type_to_string t) ^ ", " ^ fld_str rest
            in
                "{ " ^ fld_str fields ^ " }"
            end
        | type_to_string (Types.Ref t) = "ref " ^ (type_to_string t)

    (* Alias per printtype *)
    fun printtype Types.int = "int"
        | printtype Types.bool = "bool"
        | printtype Types.unit = "unit"
        | printtype (Types.Arrow (t1, t2)) = (printtype t1) ^ " -> " ^ (printtype t2)
        | printtype (Types.RecordType fields) =
            let
                fun fld_print [] = ""
                | fld_print ((l,t)::[]) = l ^ " : " ^ (printtype t)
                | fld_print ((l,t)::rest) = l ^ " : " ^ (printtype t) ^ ", " ^ fld_print rest
            in
                "{ " ^ fld_print fields ^ " }"
            end
        | printtype (Types.Ref t) = "ref " ^ (printtype t)

end;
