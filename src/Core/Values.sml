(* Operazioni sui valori e predicati *)

structure Values = struct
    (* Determina se un'espressione è un valore (cioè completamente valutata) *)
    fun is_value (Integer n) = true
        | is_value (Boolean b) = true
        | is_value Skip = true
        | is_value (Fn (x, t, e)) = true  (* Le funzioni sono valori *)
        | is_value (Record fields) = List.all (fn (_,e) => is_value e) fields
        | is_value _ = false

    fun value_to_string (Integer n) = makestring n
        | value_to_string (Boolean b) = if b then "true" else "false"
        | value_to_string Skip = "skip"
        | value_to_string (Fn _) = "<function>"
        | value_to_string (Record fields) =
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
    fun arg_type_of_value (Integer _) = SOME int
        | arg_type_of_value (Boolean _) = SOME bool
        | arg_type_of_value Skip = SOME unit
        | arg_type_of_value (Fn (_, t, _)) = SOME t
        | arg_type_of_value (Record fields) =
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
                    SOME ts => SOME (RecordType ts)
                    | NONE => NONE)
            end
        | arg_type_of_value _ = NONE
end;
