(* Regole di riduzione Small-step *)

structure SmallStep = struct
    (* Semantica Operazionale Small Step *)
    (* (exp, mem) -> (exp', mem') *)
    fun reduce (Syntax.Integer n,s) = NONE  (* Gli int non si riducono *)
        | reduce (Syntax.Boolean b,s) = NONE  (* I bool non si riducono *)
        | reduce (Syntax.Op (e1,opr,e2),s) = (
            case (e1,opr,e2) of
                (Syntax.Integer n1, Syntax.Plus, Syntax.Integer n2) => SOME(Syntax.Integer (n1+n2), s)    (* Calcola addizione *)
                | (Syntax.Integer n1, Syntax.GTEQ, Syntax.Integer n2) => SOME(Syntax.Boolean (n1 >= n2), s) (* Calcola confronto *)
                | (e1,opr,e2) => (
                    (* LEFT TO RIGHT *)
                    if (is_value e1) then (
                        case reduce (e2,s) of
                            SOME (e2',s') => SOME (Syntax.Op(e1,opr,e2'),s')   (* Riduci operando destro se il sinistro è un valore *)
                            | NONE => NONE
                    )
                    else (
                        case reduce (e1,s) of
                            SOME (e1',s') => SOME(Syntax.Op(e1',opr,e2),s')    (* Riduci operando sinistro per primo *)
                            | NONE => NONE
                    )
                )
        )
        | reduce (Syntax.If (e1,e2,e3),s) = (
            case e1 of
                Syntax.Boolean(true) => SOME(e2,s)   (* Se la condizione è vera, scegli il ramo 'then' *)
                | Syntax.Boolean(false) => SOME(e3,s)  (* Se la condizione è falsa, scegli il ramo 'else' *)
                | _ => (
                    case reduce (e1,s) of
                        SOME(e1',s') => SOME(Syntax.If(e1',e2,e3),s')  (* Riduci la condizione per prima *)
                        | NONE => NONE
                )
        )
        | reduce (Syntax.Deref l,s) = (
            case lookup (s,l) of
                SOME n => SOME(Syntax.Integer n,s) (* Ottieni il valore alla locazione l *)
                | NONE => raise Fail ("Locazione non definita: " ^ l)
            )
        | reduce (Syntax.Assign (l,e),s) = (
            case e of
                Syntax.Integer n => (
                    case update (s,(l,n)) of
                        SOME s' => SOME(Syntax.Skip, s')   (* Assegna valore intero alla locazione, l'assegnamento è completato e si trasforma in Skip *)
                        | NONE => raise Fail ("Impossibile aggiornare la locazione: " ^ l)
                )
                | _ => (
                    case reduce (e,s) of
                        SOME (e',s') => SOME(Syntax.Assign (l,e'), s') (* Riduci l'espressione per prima *)
                        | NONE => NONE
                )
        )
        | reduce (Syntax.While (e1,e2),s) = SOME(Syntax.If(e1,Syntax.Seq(e2,Syntax.While(e1,e2)),Syntax.Skip),s) (* Riscrive while come if-then-else *)
        (* NOTA: La riduzione di While usa la regola standard di riscrittura:
        while e1 do e2 ≡ if e1 then (e2; while e1 do e2) else skip *)
        | reduce (Syntax.Skip,s) = NONE  (* Skip non si riduce *)
        | reduce (Syntax.Seq (e1,e2),s) = (
            case e1 of
                Syntax.Skip => SOME(e2,s)  (* Prima espressione completata, passa alla seconda *)
                | _ => (
                    case reduce (e1,s) of
                        SOME (e1',s') => SOME(Syntax.Seq (e1',e2), s') (* Riduci la prima espressione *)
                        | NONE => NONE
                )
        )
        | reduce (Syntax.Choice(e1, e2), s) = (  
            (* Scelta single thread, solo un ramo viene eseguito se entrambi possono fare uno step *)
            case (reduce(e1, s), reduce(e2, s)) of
                (SOME(e1', s1'), SOME(e2', s2')) =>
                (* Se si vuole favorire un ramo, si può alterare qua la probabilità. Più 0.5 è alto più il ramo 1 è favorito *)
                if rand() < 0.5 then SOME(e1', s1')  (* Scegli non-deterministicamente il primo ramo *)
                                else SOME(e2', s2')  (* Scegli non-deterministicamente il secondo ramo *)

                (* In questi casi scegli sempre quello non in deadlock *)
                |(SOME(e1', s1'), NONE) => SOME(e1', s1')  (* Solo il primo ramo può ridursi *)
                |(NONE, SOME(e2', s2')) => SOME(e2', s2')  (* Solo il secondo ramo può ridursi *)
                |(NONE, NONE) => NONE  (* Nessun ramo può ridursi *)
        )
        | reduce (Syntax.Parallel(e1, e2), s) = (
            (* Scelta multi thread, i processi sono eseguiti tutti *)
            case e1 of
                Syntax.Skip => SOME(e2, s)  (* Primo processo completato, continua con il secondo *)
                | _ => (
                    case e2 of
                        Syntax.Skip => SOME(e1, s)  (* Secondo processo completato, continua con il primo *)
                        | _ => case(reduce(e1, s), reduce(e2, s)) of
                                    (SOME(e1', s1'), SOME(e2', s2')) =>
                                        (* Per favorire un processo, si può alterare la probabilità
                                        if rand() < 0.8 then SOME(Parallel(e1', e2), s1')  (* Favorisce il primo processo con probabilità 80% *)
                                        Per simulare un modello a turni, si potrebbe memorizzare il processo appena eseguito e favorire l'altro *)
                                        if rand() < 0.5 then SOME(Syntax.Parallel(e1', e2), s1')  (* Riduci non-deterministicamente il primo processo *)
                                                        else SOME(Syntax.Parallel(e1, e2'), s2')  (* Riduci non-deterministicamente il secondo processo *)
                                    (* In questi casi scegli sempre quello non in deadlock *)
                                    |(SOME(e1', s1'), NONE) => SOME(Syntax.Parallel(e1', e2), s1')  (* Solo il primo processo può ridursi *)
                                    |(NONE, SOME(e2', s2')) => SOME(Syntax.Parallel(e1, e2'), s2')  (* Solo il secondo processo può ridursi *)
                                    |(NONE, NONE) => NONE  (* Nessun processo può ridursi *)
                )
        )
        | reduce(Syntax.Await(e1, e2), s) =
            (* Funzione ausiliaria per valutare completamente un'espressione fino a un valore *)
            let fun evaluate(e, s) = case reduce(e, s) of
                                        NONE => (e, s)
                                        | SOME(e', s') => evaluate(e', s')
            in (
                case evaluate(e1, s) of
                    (* Vi è busy waiting, quindi si aspetta che e1 diventi true *)
                    (Syntax.Boolean true, s') => (
                        (* Se la condizione è vera, posso provare ad eseguire il blocco protetto *)
                        case evaluate(e2, s') of
                            (Syntax.Skip, s'') => SOME(Syntax.Skip, s'')  (* Blocco protetto completato, ovvero e2 va direttamente a Skip *)
                            | _ => SOME(Syntax.Await(e1, e2), s)  (* Blocco protetto bloccato, riprova *)
                    )
                    | (Syntax.Boolean false, s') => SOME(Syntax.Await(e1, e2), s)  (* Condizione falsa, riprova *)
                    | _ => NONE  (* Condizione non booleana *)
            )
            end
        (* L'await garantisce l'atomicità valutando completamente e2 solo quando e1 è vera.
        La semantica garantisce che o tutto e2 viene eseguito o niente di esso, senza interleaving *)
        (* Per implementare un timeout sull'await, si potrebbe aggiungere un contatore
        e dopo un certo numero di tentativi falliti, permettere l'esecuzione di altri processi *)
        | reduce (Syntax.Var x, s) = NONE (* Le variabili non si riducono da sole *)
        | reduce (Syntax.Fn (x, t, e), s) = NONE (* Le funzioni sono valori e non si riducono *)
        | reduce (Syntax.Cast (t, e), s) = (
            if is_value e then (
                (* controllo dinamico e taglio dei campi extra per i target record *)
                case (t, e) of
                    (RecordType targetFields, Syntax.Record srcFields) => (
                        let fun find_field [] lab = NONE
                                    | find_field ((l,v)::rest) lab = if l = lab then SOME v else find_field rest lab
                        (* build restituisce SOME(record) se tutto ok, altrimenti solleva Fail*)
                            fun build [] acc = SOME (Syntax.Record (rev acc))
                                    | build ((lab, treq)::rest) acc = (
                                        case find_field srcFields lab of
                                            SOME v => (
                                                case arg_type_of_value v of
                                                    SOME tv => 
                                                        if subtype tv treq then build rest ((lab, v)::acc)
                                                        else (
                                                            (* campo presente ma tipo incompatibile: includiamo valore sorgente e tipi *)
                                                            raise Fail (
                                                                "Runtime: downcast fallito per campo '" ^ lab ^ "': atteso tipo " ^ (type_name treq) ^ ", ma ottenuto " ^ (type_name tv) ^
                                                                ". Valore sorgente del campo: " ^ value_to_string v ^ ". Tipo target richiesto: " ^ (type_name t) ^ ".")
                                                        )
                                                    | NONE => (
                                                        (* campo presente ma non riconosciamo il tipo del suo valore: mostriamo il valore *)
                                                        raise Fail ("Runtime: downcast fallito per campo '" ^ lab ^ "': tipo del campo sorgente non riconosciuto. Valore sorgente del campo: " ^ value_to_string v ^ ".")
                                                    )
                                            )
                                            | NONE => (
                                                let
                                                    val srcTypeStr = (case arg_type_of_value (Syntax.Record srcFields) of SOME st => type_name st | NONE => "sconosciuto")
                                                in
                                                    raise Fail ("Runtime: downcast fallito: il valore runtime non contiene il campo '" ^ lab ^ "' richiesto dal tipo target " ^ (type_name t) ^ " (valore sorgente: " ^ srcTypeStr ^ ")")
                                                end
                                            )
                                    )
                                in
                                (case build targetFields [] of
                                    SOME recval => SOME (recval, s)
                                    | NONE => NONE (* mai raggiunto: build solleva il Fail con motivazione dettagliata *)
                                )
                            end
                    )
                    | (_, _) => (
                        (* Se il target è una freccia e la sorgente è una funzione, forniamo messaggio specifico *)
                            (case (t, e) of
                                (Arrow (argT, resT), Syntax.Fn (_, srcParamT, _)) => (
                                    if subtype argT srcParamT then SOME (e, s)
                                    else 
                                        raise Fail (
                                            "Runtime: downcast fallito a tipo " ^ (type_name t) ^
                                            ": parametro incompatibile. Il valore sorgente è una funzione con parametro " ^ (type_name srcParamT) ^
                                            ", ma il contesto richiede una funzione che accetti " ^ (type_name argT) ^ ".\n" ^
                                            "Per la controvarianza degli argomenti serve: " ^ (type_name argT) ^ " <: " ^ (type_name srcParamT)
                                        )
                                )
                                | _ => (
                                    if value_has_type e t then SOME (e, s)
                                    else (
                                        let val srcTypeStr = (case e of
                                            Syntax.Fn (_, p, _) => "funzione con parametro " ^ (type_name p)
                                            | Syntax.Record flds => (case arg_type_of_value e of SOME st => type_name st | NONE => "record(non riconosciuto)")
                                            | _ => (case arg_type_of_value e of SOME st => type_name st | NONE => "sconosciuto"))
                                        in raise Fail (
                                            "Runtime: downcast fallito a tipo " ^ (type_name t) ^ " da tipo " ^ srcTypeStr ^
                                            ".\nControllo fallito: il valore runtime non è compatibile con il tipo target."
                                        ) 
                                        end
                                    )
                                )
                            )
                    )
                ) else (
                    case reduce (e, s) of
                        SOME (e', s') => SOME (Syntax.Cast (t, e'), s')
                    | NONE => NONE
                )
            )
        | reduce (Syntax.App (e1, e2), s) = (
            case e1 of
                Syntax.Fn (x, t, body) =>
                    if is_value e2 then 
                        check_and_apply_fn_value (Syntax.Fn (x, t, body), e2, s)
                    else (
                        case reduce (e2, s) of 
                            SOME (e2', s') => SOME (Syntax.App (Syntax.Fn (x, t, body), e2'), s') 
                            | NONE => NONE
                    )
                | _ => (
                    case reduce (e1, s) of
                        SOME (e1', s') => SOME (Syntax.App (e1', e2), s')
                        | NONE => NONE
                    )
        )
        | reduce (Syntax.AppCBN (e1, e2), s) = (
            case e1 of
                Syntax.Fn (x, t, body) =>
                    (* CBN: non valutiamo e2, sostituiamo direttamente l'espressione nel corpo *)
                    SOME (subst e2 x body, s)
            | _ => (
                    case reduce (e1, s) of
                        SOME (e1', s') => SOME (Syntax.AppCBN (e1', e2), s')
                    | NONE => NONE
                )
        )
        | reduce (Syntax.Record fields, s) = (
            (* Valuta i campi da sinistra a destra. Se un campo non è un valore, riducilo. *)
            let fun reduce_fields [] = NONE
                    | reduce_fields ((lab,e)::rest) =
                        if is_value e then (
                            case reduce_fields rest of
                                NONE => NONE
                            | SOME rest' => SOME ((lab,e)::rest')
                        ) else (
                            case reduce (e,s) of
                                SOME (e', s') => SOME ((lab,e')::rest)
                            | NONE => NONE
                        )
            in
                case fields of
                    [] => SOME (Syntax.Record [], s)
                    | _ => (
                        (* We try to evaluate leftmost non-value field by delegating to reduce_fields. *)
                        let fun aux acc [] = NONE
                            | aux acc ((lab,e)::rest) =
                            if is_value e then aux (acc @ [(lab,e)]) rest
                            else (
                                case reduce (e,s) of
                                    SOME (e', s') => SOME (Syntax.Record (acc @ [(lab,e')] @ rest), s')
                                    | NONE => NONE
                            )
                        in aux [] fields end
                    )
            end
        )
        | reduce (Syntax.Proj (lab, e), s) = (
            case e of
                Syntax.Record fields => (
                (* Trova l'etichetta nei campi (le etichette sono ordinate ma accettiamo la ricerca per nome) *)
                    let fun find [] = NONE
                            | find ((l,v)::rest) = if l = lab then SOME v else find rest
                    in
                        case find fields of
                            SOME v => if is_value v then SOME (v, s) else NONE
                            | NONE => raise Fail ("Label non trovata nella proiezione: " ^ lab)
                    end
                )
                | _ => (
                        case reduce (e,s) of
                            SOME (e', s') => SOME (Syntax.Proj (lab, e'), s')
                        | NONE => NONE
                    )
        )
        | reduce (Syntax.Let (x, t, e1, e2), s) =
            if is_value e1 then
                (* Sostituzione CBV: prima adattiamo/ritagliamo il valore al tipo annotato t per rispettare il binding statico. *)
                let
                    val vcast = value_cast_to_type (t, e1)
                in SOME (subst vcast x e2, s) end
            else
                (* COMPORTAMENTO CALL-BY-VALUE *)
                (* Riduci prima l'espressione di binding *)
                (
                    case reduce (e1, s) of
                        SOME (e1', s') => SOME (Syntax.Let (x, t, e1', e2), s')
                        | NONE => NONE
                )

        | reduce (Syntax.LetCBN (x, t, e1, e2), s) =
            (* Call-by-name: sostituiamo l'espressione e1 direttamente in e2 senza valutarla *)
            SOME (subst e1 x e2, s)

    (* Valuta un'espressione a un valore applicando ripetutamente reduce *)
    (* Semantica Operazionale Small Step *)
    fun evaluate (e,s) = case reduce (e,s) of
        NONE => (e,s)  (* Nessuna ulteriore riduzione possibile *)
        | SOME (e',s') => evaluate (e',s')  (* Continua la riduzione *)
end;
