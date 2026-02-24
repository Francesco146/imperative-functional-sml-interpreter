structure Values = struct
    
    fun is_value (Syntax.Integer n) = true
        | is_value (Syntax.Boolean b) = true
        | is_value Syntax.Skip = true
        | is_value (Syntax.Fn (x, t, e)) = true  
        | is_value (Syntax.Record fields) = List.all (fn (_,e) => is_value e) fields
        | is_value (Syntax.Loc _) = true         
        | is_value _ = false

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

    fun value_to_string v = value_to_string_typed NONE v

    fun arg_type_of_value (Syntax.Integer _) = SOME Types.int
        | arg_type_of_value (Syntax.Boolean _) = SOME Types.bool
        | arg_type_of_value Syntax.Skip = SOME Types.unit
        | arg_type_of_value (Syntax.Fn (_, t, _)) = SOME t
        | arg_type_of_value (Syntax.Record fields) =
            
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
