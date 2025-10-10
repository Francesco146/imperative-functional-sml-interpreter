(* Cast di valori runtime e controllo dei tipi *)

structure ValueCast = struct
    (* Converte un valore runtime in un tipo statico di target, restituendo un valore (eventualmente tagliato).
        Logica simile alla riduzione/valutazione di cast, ma opera esclusivamente su espressioni di valore.
        Genera un errore in caso di valori incompatibili.
    *)
    fun value_cast_to_type (t, v) = (
        case (t, v) of
            (RecordType targetFields, Record srcFields) => (
                let fun find_field [] lab = NONE
                        | find_field ((l,v)::rest) lab = if l = lab then SOME v else find_field rest lab
                    fun build [] acc = Record (rev acc)
                        | build ((lab, treq)::rest) acc = (
                            case find_field srcFields lab of
                                SOME fv => (
                                    case arg_type_of_value fv of
                                        SOME tv => 
                                            if subtype tv treq then 
                                                build rest ((lab, fv)::acc)
                                            else 
                                                raise Fail (
                                                    "Runtime: downcast fallito per campo '" ^ lab ^ "': atteso tipo " ^ (type_name treq) ^ ", ma ottenuto " ^ (type_name tv) ^ ". Valore sorgente del campo: " ^ value_to_string fv ^ "."
                                                )
                                        | NONE => raise Fail (
                                            "Runtime: downcast fallito per campo '" ^ lab ^ "': tipo del campo sorgente non riconosciuto. Valore sorgente del campo: " ^ value_to_string fv ^ "."
                                        )
                                )
                                | NONE => (
                                    let 
                                        val srcTypeStr = (case arg_type_of_value (Record srcFields) of SOME st => type_name st | NONE => "sconosciuto")
                                    in 
                                        raise Fail (
                                            "Runtime: downcast fallito: il valore runtime non contiene il campo '" ^ lab ^ "' richiesto dal tipo target " ^ (type_name t) ^ " (valore sorgente: " ^ srcTypeStr ^ ")"
                                        )
                                    end
                                )
                        )
                in build targetFields [] end
            )
            | (Arrow (argT, resT), Fn (_, srcParamT, _)) => (
                if subtype argT srcParamT then v
                else 
                    raise Fail (
                        "Runtime: downcast fallito a tipo " ^ (type_name t) ^ ": parametro incompatibile. Il valore sorgente è una funzione con parametro " ^ (type_name srcParamT) ^ ", ma il contesto richiede una funzione che accetti " ^ (type_name argT) ^ "."
                    )
                )
            | (_, _) => (
                case arg_type_of_value v of
                    NONE => raise Fail ("Runtime: downcast fallito: argomento non riconosciuto")
                    | SOME tv => 
                        if tv = t then v 
                        else raise Fail (
                            "Runtime: downcast fallito a tipo " ^ (type_name t) ^ " da tipo " ^ (type_name tv) ^ "."
                        )
            )
        )

    (* Controllo runtime se un valore runtime 'v' è di tipo 't' (utilizzato per i downcast dinamici) *)
    fun value_has_type v t = (
        case (v, t) of
            (Fn (_, paramT, _), Arrow (argT, _)) =>
            (* Controllo per valori funzione a runtime: per la controvarianza degli argomenti,
                una funzione il cui parametro ha tipo "paramT" può essere usata dove si richiede
                Arrow(argT, _) se vale argT <: paramT. In altre parole, per poter usare una funzione
                con parametro "paramT" in un contesto che richiede "argT", serve che argT sia
                sottotipo di paramT (gli argomenti sono invertiti nella relazione). *)
                subtype argT paramT
            | (Record fieldsV, RecordType fieldsT) => (
                let fun find [] lab = NONE
                        | find ((l,t)::rest) lab = if l = lab then SOME t else find rest lab
                    fun check [] = true
                        | check ((l,t)::rest) = (
                            case find fieldsV l of
                                SOME v => (
                                    case arg_type_of_value v of
                                        SOME tv => (subtype tv t) andalso check rest
                                        | NONE => false)
                                | NONE => false
                        )
                in check fieldsT end
            )
            | _ => (
                case arg_type_of_value v of
                    NONE => false
                    | SOME tv => (tv = t)
            )
        )

    (* Helper che centralizza il controllo del tipo dell'argomento e l'applicazione (beta-reduction).
        Riceve: la funzione Fn(x,t,body), l'argomento valore v e lo store s.
        Se i tipi combaciano ritorna SOME(subst v x body, s), altrimenti solleva Fail con messaggio chiaro.
    *)
    fun check_and_apply_fn_value (f, v, s) =
        (case f of
            Fn (x, t, body) => (
                (* Delega a value_cast_to_type che esegue i controlli di runtime necessari
                   inclusa la controvarianza/covarianza Arrow per i valori funzione. Se il cast
                   fallisce solleverà Fail; altrimenti sostituiamo. *)
                let val v' = value_cast_to_type (t, v)
                in SOME (subst v' x body, s) end
            )
            | _ => raise Fail "Applicazione non su funzione"
        )
end;
