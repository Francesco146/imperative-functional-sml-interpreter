structure BigStepCBV = struct

    val eval =
        let
            fun eval' (depth, exp, s) = 
            let val _ = DivergenceGuard.check_iteration_limit (depth, "BigStepCBV", DivergenceGuard.get_bigstep_cbv_max (), exp)
            in case exp of
                
                Syntax.Integer n => (Syntax.Integer n, s)

                | Syntax.Boolean b => (Syntax.Boolean b, s)

                | Syntax.Loc l => (Syntax.Loc l, s)

                | Syntax.Skip => (Syntax.Skip, s)
                
                | Syntax.Not e =>
                    let
                        val (v, s1) = eval' (depth-1, e, s)
                    in
                        (Operators.apply_not v, s1)
                    end
                
                | Syntax.Op (e1, opr, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                        val (v2, s2) = eval' (depth-1, e2, s1)
                    in
                        (Operators.apply_operator (v1, opr, v2), s2)
                    end
                
                | Syntax.If (e1, e2, e3) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                    in
                        case v1 of
                            Syntax.Boolean true => eval' (depth-1, e2, s1)
                            | Syntax.Boolean false => eval' (depth-1, e3, s1)
                            | _ => raise Fail ("La condizione dell'if deve essere booleana, valore: " ^ PrintExpr.printexp v1)
                    end
                
                | Syntax.Deref e =>
                    let val (ve, s1) = eval' (depth-1, e, s)
                    in
                        case ve of
                            Syntax.Loc l => (case Store.lookup (s1, l) of SOME v => (v, s1) | NONE => raise Fail ("Locazione non definita: " ^ l))
                            | _ => raise Fail ("Dereferenziazione su valore non-loc: " ^ PrintExpr.printexp ve)
                    end
                
                | Syntax.Assign (e1, e2) =>
                    let val (lv, s1) = eval' (depth-1, e1, s)
                    in
                        case lv of
                            Syntax.Loc l => (
                                let val (v2, s2) = eval' (depth-1, e2, s1)
                                in case Store.update (s2, (l, v2)) of
                                    SOME s' => (Syntax.Skip, s')
                                    | NONE => raise Fail ("Impossibile aggiornare la locazione: " ^ l)
                                end
                            )
                            | _ => raise Fail ("Assegnamento su non-loc: " ^ PrintExpr.printexp lv)
                    end
                
                | Syntax.Seq (e1, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                    in
                        eval' (depth-1, e2, s1)
                    end
                
                | Syntax.While (e1, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                    in
                        case v1 of
                            Syntax.Boolean true =>
                                let
                                    val (_, s2) = eval' (depth-1, e2, s1)
                                in
                                    eval' (depth-1, Syntax.While (e1, e2), s2)
                                end
                            | Syntax.Boolean false => (Syntax.Skip, s1)
                            | _ => raise Fail ("La condizione del while deve essere booleana, valore: " ^ PrintExpr.printexp v1)
                    end
                
                | Syntax.Choice (e1, e2) =>
                    if RandomUtil.rand() < 0.5 then eval' (depth-1, e1, s) else eval' (depth-1, e2, s)
                
                | Syntax.Parallel (e1, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                        val (v2, s2) = eval' (depth-1, e2, s1)
                    in
                        (Syntax.Skip, s2)
                    end
                
                | Syntax.Await (e1, e2) => 
                    
                    let fun eval_wrapper (e, st) = eval' (depth-1, e, st)
                    in SharedEvaluationCore.eval_await (e1, e2, s, eval_wrapper) end
                
                | Syntax.Var x => raise Fail ("Variabile non definita: " ^ x)
                
                | Syntax.Fn (x, t, e) => (Syntax.Fn (x, t, e), s)
                
                | Syntax.App (e1, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                    in
                        case v1 of
                            Syntax.Fn (x, t, body) =>
                                let
                                    val (v2, s2) = eval' (depth-1, e2, s1)
                                in (
                                    case Casts.check_and_apply_fn_value (Syntax.Fn (x, t, body), v2, s2) of
                                        SOME (e', s') => eval' (depth-1, e', s')
                                        | NONE => raise Fail "Errore interno nell'applicazione"
                                )
                                end
                            | _ => raise Fail ("Applicazione non su funzione: " ^ PrintExpr.printexp v1)
                    end
                
                | Syntax.AppCBN (e1, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                    in
                        case v1 of
                            Syntax.Fn (x, t, body) => eval' (depth-1, Substitution.subst e2 x body, s1)
                            | _ => raise Fail ("Applicazione CBN non su funzione (big-step CBV evaluator): " ^ PrintExpr.printexp v1)
                    end
                
                | Syntax.Record fields =>
                    
                    let fun eval_wrapper (e, st) = eval' (depth-1, e, st)
                    in Records.eval_fields eval_wrapper fields s end
                
                | Syntax.Proj (lab, e) =>
                    let
                        val (v, s') = eval' (depth-1, e, s)
                    in
                        case v of
                            Syntax.Record fields => (Records.lookup_field lab fields, s')
                            | _ => raise Fail ("Proiezione su espressione non-record: " ^ PrintExpr.printexp v)
                    end
                
                | Syntax.Let (x, t, e1, e2) =>
                    let
                        val (v1, s1) = eval' (depth-1, e1, s)
                    in
                        let val vcast = Casts.value_cast_to_type (t, v1) in eval' (depth-1, Substitution.subst vcast x e2, s1) end
                    end
                
                | Syntax.LetCBN (x, t, e1, e2) =>
                    raise Fail "LetCBN incontrato nel valutatore CBV big-step (caso non gestito qui)"
                
                | Syntax.Cast (t, e) =>
                    let
                        val (v, s1) = eval' (depth-1, e, s)
                    in (
                        (Casts.value_cast_to_type (t, v), s1)
                        handle Fail msg => raise Fail msg
                    )
                    end
                
                | Syntax.Ref e =>
                    let
                        val (v, s1) = eval' (depth-1, e, s)
                        val l = Location.fresh_loc ()
                        val s' = (l, v) :: s1
                    in
                        (Syntax.Loc l, s')
                    end
                
                | Syntax.Fix e =>
                    let
                        val (ve, s1) = eval' (depth-1, e, s)
                    in
                        (case ve of
                            Syntax.Fn (_, Types.Arrow (argT, resT), body) =>
                                let
                                    val param_type = Fixpoint.extract_wrapper_param_type body argT
                                    val wrapper = Fixpoint.create_fixpoint_wrapper (Syntax.Fix e) param_type
                                in
                                    eval' (depth-1, Syntax.App (ve, wrapper), s1)
                                end
                            | _ => raise Fail ("Runtime: il fix si aspetta un valore funzione, ottenuto: " ^ PrintExpr.printexp ve)
                        )
                    end
                
                | Syntax.FixV e =>
                    let
                        val (ve, s1) = eval' (depth-1, e, s)
                    in
                        (case ve of
                            Syntax.Fn (_, Types.Arrow (argT, resT), body) =>
                                let
                                    val param_type = Fixpoint.extract_wrapper_param_type body argT
                                    val wrapper = Fixpoint.create_fixpoint_wrapper (Syntax.FixV e) param_type
                                in
                                    eval' (depth-1, Syntax.App (ve, wrapper), s1)
                                end
                            | _ => raise Fail ("Runtime: fixv si aspetta un valore funzione, ottenuto: " ^ PrintExpr.printexp ve)
                        )
                    end
                
                | Syntax.Rec (f, b) =>
                    eval' (depth-1, Syntax.Fix b, s)
                
                | Syntax.RecV (f, b) =>
                    eval' (depth-1, Syntax.FixV b, s)
            end
        in
            
            fn (exp, s) => eval' (DivergenceGuard.get_bigstep_cbv_max (), exp, s)
        end

end;
