structure Casts = struct
    
    fun value_cast_to_type (t, v) = (
        case (t, v) of
            (Types.RecordType targetFields, Syntax.Record srcFields) => (
                let fun find_field [] lab = NONE
                        | find_field ((l,v)::rest) lab = if l = lab then SOME v else find_field rest lab
                    fun build [] acc = Syntax.Record (List.rev acc)
                        | build ((lab, treq)::rest) acc = (
                            case find_field srcFields lab of
                                SOME fv => (
                                    case Values.arg_type_of_value fv of
                                        SOME tv => 
                                            if Subtyping.subtype tv treq then 
                                                build rest ((lab, fv)::acc)
                                            else 
                                                raise Fail (
                                                    "Runtime: downcast fallito per campo '" ^ lab ^ "': atteso tipo '" ^ (PrintType.type_name treq) ^ "', ma ottenuto '" ^ (PrintType.type_name tv) ^ "'. Valore sorgente del campo: " ^ Values.value_to_string fv ^ "."
                                                )
                                        | NONE => raise Fail (
                                            "Runtime: downcast fallito per campo '" ^ lab ^ "': tipo del campo sorgente non riconosciuto. Valore sorgente del campo: '" ^ Values.value_to_string_typed NONE fv ^ "'."
                                        )
                                )
                                | NONE => (
                                    let 
                                        val srcTypeStr = (case Values.arg_type_of_value (Syntax.Record srcFields) of SOME st => PrintType.type_name st | NONE => "sconosciuto")
                                    in 
                                        raise Fail (
                                            "Runtime: downcast fallito: il valore runtime non contiene il campo '" ^ lab ^ "' richiesto dal tipo target '" ^ (PrintType.type_name t) ^ "' (valore sorgente: '" ^ srcTypeStr ^ "')"
                                        )
                                    end
                                )
                        )
                in build targetFields [] end
            )
            | (Types.Arrow (argT, resT), Syntax.Fn (_, srcParamT, _)) => (
                if Subtyping.subtype argT srcParamT then v
                else 
                    raise Fail (
                        "Runtime: downcast fallito a tipo '" ^ (PrintType.type_name t) ^ "': parametro incompatibile. Il valore sorgente è una funzione con parametro '" ^ (PrintType.type_name srcParamT) ^ "', ma il contesto richiede una funzione che accetti '" ^ (PrintType.type_name argT) ^ "'."
                    )
                )
            
            | (Types.Ref _, Syntax.Loc _) => v
            | (_, _) => (
                case Values.arg_type_of_value v of
                    NONE => raise Fail ("Runtime: downcast fallito: argomento non riconosciuto")
                    | SOME tv => 
                        if tv = t then v 
                        else raise Fail (
                            "Runtime: downcast fallito a tipo '" ^ (PrintType.type_name t) ^ "' da tipo '" ^ (PrintType.type_name tv) ^ "'."
                        )
            )
        )
    
    fun check_and_apply_fn_value (f, v, s) =
        (case f of
            Syntax.Fn (x, t, body) => (
                let val v' = value_cast_to_type (t, v)
                in SOME (Substitution.subst v' x body, s) end
            )
            | _ => raise Fail "Applicazione non su funzione"
        )
    
end;
