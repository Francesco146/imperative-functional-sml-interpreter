structure SmallStep = struct
    
    fun reduce (Syntax.Integer n, s) = NONE
        
        | reduce (Syntax.Boolean b, s) = NONE  
        
        | reduce (Syntax.Op (e1,opr,e2),s) = (
            if (Values.is_value e1 andalso Values.is_value e2) then
                SOME(Operators.apply_operator (e1, opr, e2), s)
            else if (Values.is_value e1) then
                case reduce (e2,s) of
                    SOME (e2',s') => SOME (Syntax.Op(e1,opr,e2'),s')
                    | NONE => NONE
            else
                case reduce (e1,s) of
                    SOME (e1',s') => SOME(Syntax.Op(e1',opr,e2),s')
                    | NONE => NONE
        )
        
        | reduce (Syntax.Not e, s) = (
            if Values.is_value e then
                SOME (Operators.apply_not e, s)
            else
                case reduce (e, s) of
                    SOME (e', s') => SOME (Syntax.Not e', s')
                    | NONE => NONE
        )
        
        | reduce (Syntax.If (e1,e2,e3),s) = (
            case e1 of
                Syntax.Boolean(true) => SOME(e2,s)
                | Syntax.Boolean(false) => SOME(e3,s)
                | _ => (
                    case reduce (e1,s) of
                        SOME(e1',s') => SOME(Syntax.If(e1',e2,e3),s')
                        | NONE => NONE
                )
        )
        
        | reduce (Syntax.Deref e,s) = (
            if Values.is_value e then (
                case e of
                    Syntax.Loc l => (case Store.lookup (s,l) of SOME v => SOME(v,s) | NONE => raise Fail ("Locazione non definita: " ^ l))
                    | _ => raise Fail ("Dereferenziazione su valore non-loc: " ^ PrintExpr.printexp e)
            ) else (
                case reduce (e,s) of
                    SOME (e',s') => SOME (Syntax.Deref e', s')
                    | NONE => NONE
            )
        )
        
        | reduce (Syntax.Assign (e1,e2),s) = (
            if Values.is_value e1 then (
                case e1 of
                    Syntax.Loc l => (
                        if Values.is_value e2 then (
                            case Store.update (s, (l, e2)) of
                                SOME s' => SOME(Syntax.Skip, s')
                                | NONE => raise Fail ("Impossibile aggiornare la locazione: " ^ l)
                        ) else (
                            case reduce (e2, s) of
                                SOME (e2', s') => SOME (Syntax.Assign (e1, e2'), s')
                                | NONE => NONE
                        )
                    )
                    | _ => raise Fail ("Assegnamento su non-loc: " ^ PrintExpr.printexp e1)
            ) else (
                case reduce (e1, s) of
                    SOME (e1', s') => SOME (Syntax.Assign (e1', e2), s')
                    | NONE => NONE
            )
        )
        
        | reduce (Syntax.While (e1,e2),s) = SOME(Syntax.If(e1,Syntax.Seq(e2,Syntax.While(e1,e2)),Syntax.Skip),s)
        
        | reduce (Syntax.Skip,s) = NONE
        
        | reduce (Syntax.Seq (e1,e2),s) = (
            case e1 of
                Syntax.Skip => SOME(e2,s)  
                | _ => (
                    case reduce (e1,s) of
                        SOME (e1',s') => SOME(Syntax.Seq (e1',e2), s') 
                        | NONE => NONE
                )
        )
        
        | reduce (Syntax.Choice(e1, e2), s) = (
            case (reduce(e1, s), reduce(e2, s)) of
                (SOME(e1', s1'), SOME(e2', s2')) =>
                    if RandomUtil.rand() < 0.5 then SOME(e1', s1')
                    else SOME(e2', s2')
                |(SOME(e1', s1'), NONE) => SOME(e1', s1')
                |(NONE, SOME(e2', s2')) => SOME(e2', s2')
                |(NONE, NONE) => NONE
        )
        
        | reduce (Syntax.Parallel(e1, e2), s) = (
            case e1 of
                Syntax.Skip => SOME(e2, s)
                | _ => (
                    case e2 of
                        Syntax.Skip => SOME(e1, s)
                        | _ => case(reduce(e1, s), reduce(e2, s)) of
                                    (SOME(e1', s1'), SOME(e2', s2')) =>
                                        if RandomUtil.rand() < 0.5 then SOME(Syntax.Parallel(e1', e2), s1')
                                        else SOME(Syntax.Parallel(e1, e2'), s2')
                                    |(SOME(e1', s1'), NONE) => SOME(Syntax.Parallel(e1', e2), s1')
                                    |(NONE, SOME(e2', s2')) => SOME(Syntax.Parallel(e1, e2'), s2')
                                    |(NONE, NONE) => NONE
                )
        )
        
        | reduce(Syntax.Await(e1, e2), s) =
            let fun evaluate(e, s) = case reduce(e, s) of
                                        NONE => (e, s)
                                        | SOME(e', s') => evaluate(e', s')
            in (
                case evaluate(e1, s) of
                    (Syntax.Boolean true, s') => (
                        case evaluate(e2, s') of
                            (Syntax.Skip, s'') => SOME(Syntax.Skip, s'')
                            | _ => SOME(Syntax.Await(e1, e2), s)
                    )
                    | (Syntax.Boolean false, s') => SOME(Syntax.Await(e1, e2), s)
                    | _ => NONE
            )
            end
        
        | reduce (Syntax.Var x, s) = NONE

        | reduce (Syntax.Fn (x, t, e), s) = NONE

        | reduce (Syntax.Cast (t, e), s) = (
            if Values.is_value e then (
                SOME (Casts.value_cast_to_type (t, e), s)
                handle Fail msg => raise Fail msg
            ) else (
                case reduce (e, s) of
                    SOME (e', s') => SOME (Syntax.Cast (t, e'), s')
                | NONE => NONE
            )
        )
        
        | reduce (Syntax.Ref e, s) = (
            if Values.is_value e then (
                let val l = Location.fresh_loc () in SOME (Syntax.Loc l, (l, e)::s) end
            ) else (
                case reduce (e, s) of
                    SOME (e', s') => SOME (Syntax.Ref e', s')
                    | NONE => NONE
            )
        )       
        
        | reduce (Syntax.App (e1, e2), s) = (
            case e1 of
                Syntax.Fn (x, t, body) =>
                    if Values.is_value e2 then 
                        Casts.check_and_apply_fn_value (Syntax.Fn (x, t, body), e2, s)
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
                    SOME (Substitution.subst e2 x body, s)
            | _ => (
                    case reduce (e1, s) of
                        SOME (e1', s') => SOME (Syntax.AppCBN (e1', e2), s')
                    | NONE => NONE
                )
        )
        
        | reduce (Syntax.Record fields, s) = (
            if Records.all_fields_values fields then
                NONE
            else
                let fun aux acc [] = NONE
                    | aux acc ((lab,e)::rest) =
                        if Values.is_value e then aux (acc @ [(lab,e)]) rest
                        else (
                            case reduce (e,s) of
                                SOME (e', s') => SOME (Syntax.Record (acc @ [(lab,e')] @ rest), s')
                                | NONE => NONE
                        )
                in aux [] fields end
        )
        
        | reduce (Syntax.Proj (lab, e), s) = (
            case e of
                Syntax.Record fields => (
                    let val v = Records.lookup_field lab fields
                    in
                        if Values.is_value v then SOME (v, s) else NONE
                    end
                )
                | _ => (
                    case reduce (e,s) of
                        SOME (e', s') => SOME (Syntax.Proj (lab, e'), s')
                    | NONE => NONE
                )
        )
        
        | reduce (Syntax.Let (x, t, e1, e2), s) =
            if Values.is_value e1 then
                let
                    val vcast = Casts.value_cast_to_type (t, e1)
                in SOME (Substitution.subst vcast x e2, s) end
            else
                (
                    case reduce (e1, s) of
                        SOME (e1', s') => SOME (Syntax.Let (x, t, e1', e2), s')
                        | NONE => NONE
                )
        
        | reduce (Syntax.LetCBN (x, t, e1, e2), s) =
            SOME (Substitution.subst e1 x e2, s)
        
        | reduce (Syntax.Fix e, s) = (
            SOME (Syntax.AppCBN (e, Syntax.Fix e), s)
        )
        
        | reduce (Syntax.FixV e, s) = (
            case e of
                Syntax.Fn (_, Types.Arrow (argT, resT), _) =>
                    let
                        val wrapper = Fixpoint.create_fixpoint_wrapper (Syntax.FixV e) argT
                    in
                        SOME (Syntax.App (e, wrapper), s)
                    end
                | _ => (
                    if Values.is_value e then
                        raise Fail "Runtime: fixv si aspetta una funzione il cui parametro ha tipo freccia"
                    else (
                        case reduce (e, s) of
                            SOME (e', s') => SOME (Syntax.FixV e', s')
                          | NONE => NONE
                    )
                )
        )

    | reduce (Syntax.Rec (f, b), s) = SOME (Syntax.Fix b, s)
    | reduce (Syntax.RecV (f, b), s) = SOME (Syntax.FixV b, s)
    
    | reduce (Syntax.Loc _, s) = NONE

    fun evaluate_iter (count, e, s) = (
        DivergenceGuard.check_iteration_limit (count, "SmallStep", DivergenceGuard.get_smallstep_max (), e);
        case reduce (e,s) of
            NONE => (e,s)
            | SOME (e', s') => evaluate_iter (count-1, e', s')
        )

    fun evaluate (e,s) = evaluate_iter (DivergenceGuard.get_smallstep_max (), e, s)

end;
