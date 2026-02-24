structure BigStepCBN = struct
    
    val eval_cbn =
        let fun eval'_cbn (depth, exp, s) = 
            let val _ = DivergenceGuard.check_iteration_limit (depth, "BigStepCBN", DivergenceGuard.get_bigstep_cbn_max (), exp)
            in case exp of
                
                Syntax.Integer n => (Syntax.Integer n, s)

                | Syntax.Boolean b => (Syntax.Boolean b, s)

                | Syntax.Loc l => (Syntax.Loc l, s)

                | Syntax.Skip => (Syntax.Skip, s)

                | Syntax.Not e =>
                    let
                        val (v, s1) = eval'_cbn (depth-1, e, s)
                    in
                        (Operators.apply_not v, s1)
                    end

                | Syntax.Op (e1, opr, e2) =>
                    let
                        val (v1, s1) = eval'_cbn (depth-1, e1, s)
                        val (v2, s2) = eval'_cbn (depth-1, e2, s1)
                    in
                        (Operators.apply_operator (v1, opr, v2), s2)
                    end
                
                | Syntax.If (e1, e2, e3) =>
                    let val (v1, s1) = eval'_cbn (depth-1, e1, s)
                    in case v1 of
                        Syntax.Boolean true => eval'_cbn (depth-1, e2, s1)
                        | Syntax.Boolean false => eval'_cbn (depth-1, e3, s1)
                        | _ => raise Fail ("La condizione dell'if deve essere booleana, valore: " ^ PrintExpr.printexp v1)
                    end
                
                | Syntax.Deref e =>
                    let val (ve, s1) = eval'_cbn (depth-1, e, s)
                    in case ve of
                        Syntax.Loc l => (case Store.lookup (s1, l) of SOME v => (v, s1) | NONE => raise Fail ("Locazione non definita: " ^ l))
                        | _ => raise Fail ("Dereferenziazione su valore non-loc: " ^ PrintExpr.printexp ve)
                    end

                | Syntax.Assign (e1, e2) =>
                    let val (lv, s1) = eval'_cbn (depth-1, e1, s)
                    in case lv of
                        Syntax.Loc l => (let val (v, s2) = eval'_cbn (depth-1, e2, s1) in case Store.update (s2, (l, v)) of SOME s' => (Syntax.Skip, s') | NONE => raise Fail ("Impossibile aggiornare la locazione: " ^ l) end)
                        | _ => raise Fail ("Assegnamento su non-loc: " ^ PrintExpr.printexp lv)
                    end
                
                | Syntax.Seq (e1, e2) => let val (_, s1) = eval'_cbn (depth-1, e1, s) in eval'_cbn (depth-1, e2, s1) end

                | Syntax.While (e1, e2) => let val (v1, s1) = eval'_cbn (depth-1, e1, s) in case v1 of Syntax.Boolean true => let val (_, s2) = eval'_cbn (depth-1, e2, s1) in eval'_cbn (depth-1, Syntax.While(e1,e2), s2) end | Syntax.Boolean false => (Syntax.Skip, s1) | _ => raise Fail "La condizione del while deve essere booleana" end

                | Syntax.Choice (e1, e2) => if RandomUtil.rand() < 0.5 then eval'_cbn (depth-1, e1, s) else eval'_cbn (depth-1, e2, s)

                | Syntax.Parallel (e1, e2) => let val (_, s1) = eval'_cbn (depth-1, e1, s) val (_, s2) = eval'_cbn (depth-1, e2, s1) in (Syntax.Skip, s2) end

                | Syntax.Await (e1, e2) => 
                    
                    let fun eval_wrapper (e, st) = eval'_cbn (depth-1, e, st)
                    in SharedEvaluationCore.eval_await (e1, e2, s, eval_wrapper) end

                | Syntax.Var x => raise Fail ("Variabile non definita: " ^ x)
                
                | Syntax.Fn (x, t, e) => (Syntax.Fn (x, t, e), s)
                
                | Syntax.App (e1, e2) =>
                    let val (v1, s1) = eval'_cbn (depth-1, e1, s)
                    in case v1 of
                        Syntax.Fn (x, t, body) =>
                        eval'_cbn (depth-1, Substitution.subst e2 x body, s1)
                        | _ => raise Fail ("Applicazione non su funzione: " ^ PrintExpr.printexp v1)
                    end
                
                | Syntax.AppCBN (e1, e2) =>
                    let val (v1, s1) = eval'_cbn (depth-1, e1, s)
                    in case v1 of
                        Syntax.Fn (x, t, body) => eval'_cbn (depth-1, Substitution.subst e2 x body, s1)
                        | _ => raise Fail ("Applicazione CBN non su funzione: " ^ PrintExpr.printexp v1)
                    end
                
                | Syntax.Record fields => 
                    
                    let fun eval_wrapper (e, st) = eval'_cbn (depth-1, e, st)
                    in Records.eval_fields eval_wrapper fields s end
                
                | Syntax.Proj (lab, e) => 
                    let val (v, s') = eval'_cbn (depth-1, e, s) 
                    in 
                        case v of 
                            Syntax.Record fields => (Records.lookup_field lab fields, s')
                          | _ => raise Fail ("Proiezione su espressione non-record: " ^ PrintExpr.printexp v) 
                    end
                
                | Syntax.Let (x, t, e1, e2) => 
                    let val (v1, s1) = eval'_cbn (depth-1, e1, s) 
                    in eval'_cbn (depth-1, Substitution.subst v1 x e2, s1) end
                
                | Syntax.LetCBN (x, t, e1, e2) => 
                    eval'_cbn (depth-1, Substitution.subst e1 x e2, s)
                
                | Syntax.Fix e =>
                    eval'_cbn (depth-1, Syntax.App (e, Syntax.Fix e), s)
                
                | Syntax.Rec (f, b) =>
                    eval'_cbn (depth-1, Syntax.Fix b, s)
                
                | Syntax.FixV e =>
                    eval'_cbn (depth-1, Syntax.App (e, Syntax.FixV e), s)
                
                | Syntax.RecV (f, b) =>
                    eval'_cbn (depth-1, Syntax.FixV b, s)
                
                | Syntax.Cast (t, e) =>
                    let val (v, s1) = eval'_cbn (depth-1, e, s) in
                        (Casts.value_cast_to_type (t, v), s1)
                        handle Fail msg => raise Fail msg
                    end
                
                | Syntax.Ref e =>
                    let val (v, s1) = eval'_cbn (depth-1, e, s)
                        val l = Location.fresh_loc ()
                        val s' = (l, v) :: s1
                    in (Syntax.Loc l, s') end
            end
        in 
            
            fn (exp, s) => eval'_cbn (DivergenceGuard.get_bigstep_cbn_max (), exp, s)
        end
end;
