(* Operazioni sui valori e predicati *)

structure Values = struct
    (* Determina se un'espressione è un valore (cioè completamente valutata) *)
    fun is_value (Syntax.Integer n) = true
        | is_value (Syntax.Boolean b) = true
        | is_value Syntax.Skip = true
        | is_value (Syntax.Fn (x, t, e)) = true  (* Le funzioni sono valori *)
        | is_value (Syntax.Record fields) = List.all (fn (_,e) => is_value e) fields
        | is_value _ = false

    fun value_to_string (Syntax.Integer n) = Int.toString n
        | value_to_string (Syntax.Boolean b) = if b then "true" else "false"
        | value_to_string Syntax.Skip = "skip"
        | value_to_string (Syntax.Fn _) = "<function>"
        | value_to_string (Syntax.Record fields) =
            let
                fun fld_to_str [] = ""
                    | fld_to_str ((l,v)::[]) = l ^ " = " ^ (value_to_string v)
                    | fld_to_str ((l,v)::rest) = l ^ " = " ^ (value_to_string v) ^ ", " ^ fld_to_str rest
            in
                "{ " ^ fld_to_str fields ^ " }"
            end
        | value_to_string _ = "<value>"

    (* Helper runtime: estrai il tipo dell'argomento da un valore runtime.
        Restituisce SOME t se il valore è un valore il cui "tipo dell'argomento"
        è t (Integer -> int, Boolean -> bool, Skip -> unit, Fn -> parametro annotato)
        altrimenti NONE. Questo permette controlli runtime semplici confrontando
        solo il tipo del parametro della funzione (come richiesto dal linguaggio).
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
        | arg_type_of_value _ = NONE
end;
