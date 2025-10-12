(* Utility di stampa dei Tipi *)

structure PrintType = struct
    (* Helper per stampare un nome umano leggibile per un tipo_L1 *)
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

end;
