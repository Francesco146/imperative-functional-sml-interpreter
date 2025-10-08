(* Valutatore Big-Step CBN *)

structure BigStepCBN = struct
    (* Valutatore big-step call-by-name (non valuta gli argomenti, sostituisce le espressioni) *)
    val eval_cbn =
        let fun eval'_cbn (exp, s) =
            case exp of
                Syntax.Integer n => (Syntax.Integer n, s)
                | Syntax.Boolean b => (Syntax.Boolean b, s)
                | Syntax.Skip => (Syntax.Skip, s)
                | Syntax.Op (e1, opr, e2) =>
                    let
                        val (v1, s1) = eval'_cbn (e1, s)
                        val (v2, s2) = eval'_cbn (e2, s1)
                    in
                        case (v1, opr, v2) of
                            (Syntax.Integer n1, Syntax.Plus, Syntax.Integer n2) => (Syntax.Integer (n1 + n2), s2)
                            | (Syntax.Integer n1, Syntax.GTEQ, Syntax.Integer n2) => (Syntax.Boolean (n1 >= n2), s2)
                            | _ => raise Fail "Tipo incompatibile nelle operazioni"
                    end
                | Syntax.If (e1, e2, e3) =>
                    let val (v1, s1) = eval'_cbn (e1, s)
                    in case v1 of
                        Syntax.Boolean true => eval'_cbn (e2, s1)
                        | Syntax.Boolean false => eval'_cbn (e3, s1)
                        | _ => raise Fail "La condizione dell'if deve essere booleana"
                    end
                | Syntax.Deref l => (case lookup (s, l) of SOME n => (Syntax.Integer n, s) | NONE => raise Fail ("Locazione non definita: " ^ l))
                | Syntax.Assign (l, e) =>
                    let val (v, s1) = eval'_cbn (e, s)
                    in case v of
                        Syntax.Integer n => (case update (s1, (l, n)) of SOME s' => (Syntax.Skip, s') | NONE => raise Fail ("Impossibile aggiornare la locazione: " ^ l))
                        | _ => raise Fail "Solo valori interi possono essere assegnati"
                    end
                | Syntax.Seq (e1, e2) => let val (_, s1) = eval'_cbn (e1, s) in eval'_cbn (e2, s1) end
                | Syntax.While (e1, e2) => let val (v1, s1) = eval'_cbn (e1, s) in case v1 of Syntax.Boolean true => let val (_, s2) = eval'_cbn (e2, s1) in eval'_cbn (Syntax.While(e1,e2), s2) end | Syntax.Boolean false => (Syntax.Skip, s1) | _ => raise Fail "La condizione del while deve essere booleana" end
                | Syntax.Choice (e1, e2) => if rand() < 0.5 then eval'_cbn (e1, s) else eval'_cbn (e2, s)
                | Syntax.Parallel (e1, e2) => let val (_, s1) = eval'_cbn (e1, s) val (_, s2) = eval'_cbn (e2, s1) in (Syntax.Skip, s2) end
                | Syntax.Await (e1, e2) => eval_await (e1, e2, s, eval'_cbn)
                | Syntax.Var x => raise Fail ("Variabile non definita: " ^ x)
                | Syntax.Fn (x, t, e) => (Syntax.Fn (x, t, e), s)
                | Syntax.App (e1, e2) =>
                    let val (v1, s1) = eval'_cbn (e1, s)
                    in case v1 of
                        (* In CBN non valutiamo e2: sostituiamo l'espressione e poi valutiamo il corpo *)
                        Syntax.Fn (x, t, body) =>
                        eval'_cbn (subst e2 x body, s1)
                        | _ => raise Fail "Applicazione non su funzione"
                    end
                | Syntax.AppCBN (e1, e2) =>
                    let val (v1, s1) = eval'_cbn (e1, s)
                    in case v1 of
                        Syntax.Fn (x, t, body) => eval'_cbn (subst e2 x body, s1)
                        | _ => raise Fail "Applicazione CBN non su funzione"
                    end
                | Syntax.Record fields => 
                    let fun eval_fields [] st acc = (Syntax.Record (rev acc), st)
                        | eval_fields ((l,e)::rest) st acc = let val (v, st') = eval'_cbn (e, st) in eval_fields rest st' ((l,v)::acc) end
                    in eval_fields fields s [] end
                | Syntax.Proj (lab, e) => let val (v, s') = eval'_cbn (e, s) in case v of Syntax.Record fields => let fun find [] = raise Fail ("Label non trovata nella proiezione big-step: " ^ lab) | find ((l,v)::rest) = if l = lab then v else find rest in (find fields, s') end | _ => raise Fail "Proiezione su espressione non-record" end
                | Syntax.Let (x, t, e1, e2) => let val (v1, s1) = eval'_cbn (e1, s) in eval'_cbn (subst v1 x e2, s1) end
                | Syntax.LetCBN (x, t, e1, e2) => eval'_cbn (subst e1 x e2, s)
                | Syntax.Cast (t, e) => let val (v, s1) = eval'_cbn (e, s) in (case (t, v) of (RecordType targetFields, Syntax.Record srcFields) => let fun find_field [] lab = NONE | find_field ((l,v)::rest) lab = if l = lab then SOME v else find_field rest lab fun build [] acc = (Syntax.Record (rev acc), s1) | build ((lab, treq)::rest) acc = (case find_field srcFields lab of SOME fv => (case arg_type_of_value fv of SOME tv => if subtype tv treq then build rest ((lab, fv)::acc) else raise Fail ("Runtime: downcast fallito per campo '" ^ lab ^ "': atteso tipo " ^ (type_name treq) ^ ", ma ottenuto " ^ (type_name tv) ^ ". Valore sorgente del campo: " ^ printexp fv ^ ". Tipo target richiesto: " ^ (type_name t) ^ ".") | NONE => raise Fail ("Runtime: downcast fallito per campo '" ^ lab ^ "': tipo del campo sorgente non riconosciuto. Valore sorgente del campo: " ^ printexp fv ^ ".")) | NONE => (let val srcTypeStr = (case arg_type_of_value (Syntax.Record srcFields) of SOME st => type_name st | NONE => "sconosciuto") in raise Fail ("Runtime: downcast fallito: il valore runtime non contiene il campo '" ^ lab ^ "' richiesto dal tipo target " ^ (type_name t) ^ " (valore sorgente: " ^ srcTypeStr ^ ")") end)) in build targetFields [] end | (_, _) => (case (t, v) of (Arrow (argT, resT), Syntax.Fn (_, srcParamT, _)) => (if subtype argT srcParamT then (v, s1) else raise Fail ("Runtime: downcast fallito a tipo " ^ (type_to_string t) ^ ": parametro incompatibile. Il valore sorgente è una funzione con parametro " ^ (type_to_string srcParamT) ^ ", ma il contesto richiede una funzione che accetti " ^ (type_to_string argT) ^ ".\n" ^ "Per la controvarianza degli argomenti serve: " ^ (type_to_string argT) ^ " <: " ^ (type_to_string srcParamT))) | _ => if value_has_type v t then (v, s1) else (let val srcTypeStr = (case arg_type_of_value v of SOME st => type_to_string st | NONE => "sconosciuto") in raise Fail ("Runtime: downcast fallito a tipo " ^ (type_to_string t) ^ " da tipo " ^ srcTypeStr ^ ".\nValore sorgente: " ^ value_to_string v ^ ".\nControllo fallito: il valore runtime non è compatibile con il tipo target.") end))) end
        in eval'_cbn end
end;
