structure SharedEvaluationCore = struct
    
    fun eval_await (cond, body, s, evaluator) =
        let
            fun eval_cond (e, st) = evaluator (e, st)
        in
            let
                val (v1, s1) = eval_cond (cond, s)
            in
                case v1 of
                    Syntax.Boolean true => evaluator (body, s1)
                    | Syntax.Boolean false =>
                    
                        let
                            val max_iterations = 100
                            fun try_await (0, state) = 
                                (Colors.println_colored Colors.yellow "⚠️  Await timeout: raggiunto limite massimo di tentativi"; 
                                 (Syntax.Skip, state))
                                | try_await (n, state) =
                                    let
                                        val (v, state') = eval_cond (cond, state)
                                    in
                                        case v of
                                            Syntax.Boolean true => evaluator (body, state')
                                            | Syntax.Boolean false => try_await (n-1, state')
                                            | _ => raise Fail ("La guardia dell'await deve essere booleana: " ^ PrintExpr.printexp v)
                                    end
                        in try_await (max_iterations, s1) end
                    | _ => raise Fail ("La guardia dell'await deve essere booleana: " ^ PrintExpr.printexp v1)
            end
        end
end;
