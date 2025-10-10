(* Valutatore Big-Step CBN *)

structure BigStepCBN = struct
    (* Valutatore big-step call-by-name (non valuta gli argomenti, sostituisce le espressioni) *)
    val eval_cbn =
        let fun eval'_cbn (exp, s) =
            case exp of
                Integer n => (Integer n, s)
                | Boolean b => (Boolean b, s)
                | Skip => (Skip, s)
                | Not e =>
                    let
                        val (v, s1) = eval'_cbn (e, s)
                    in
                        case v of
                            Boolean b => (Boolean (not b), s1)
                            | _ => raise Fail ("La not richiede un valore booleano: " ^ printexp v)
                    end
                | Op (e1, opr, e2) =>
                    let
                        val (v1, s1) = eval'_cbn (e1, s)
                        val (v2, s2) = eval'_cbn (e2, s1)
                    in
                        case (v1, opr, v2) of
                            (* Arithmetic *)
                            (Integer n1, Plus, Integer n2) => (Integer (n1 + n2), s2)
                            | (Integer n1, Minus, Integer n2) => (Integer (n1 - n2), s2)
                            | (Integer n1, Times, Integer n2) => (Integer (n1 * n2), s2)
                            | (Integer n1, Div, Integer n2) => if n2 = 0 then raise Fail "Runtime: divisione per zero" else (Integer (n1 div n2), s2)
                            | (Integer n1, Mod, Integer n2) => if n2 = 0 then raise Fail "Runtime: modulo per zero" else (Integer (n1 mod n2), s2)
                            (* Comparisons *)
                            | (Integer n1, Eq, Integer n2) => (Boolean (n1 = n2), s2)
                            | (Integer n1, NEQ, Integer n2) => (Boolean (n1 <> n2), s2)
                            | (Integer n1, LT, Integer n2) => (Boolean (n1 < n2), s2)
                            | (Integer n1, LTEQ, Integer n2) => (Boolean (n1 <= n2), s2)
                            | (Integer n1, GT, Integer n2) => (Boolean (n1 > n2), s2)
                            | (Integer n1, GTEQ, Integer n2) => (Boolean (n1 >= n2), s2)
                            (* Boolean ops *)
                            | (Boolean b1, And, Boolean b2) => (Boolean (b1 andalso b2), s2)
                            | (Boolean b1, Or, Boolean b2) => (Boolean (b1 orelse b2), s2)
                            (* Structural equality for bools and records *)
                            | (Boolean b1, Eq, Boolean b2) => (Boolean (b1 = b2), s2)
                            | (Boolean b1, NEQ, Boolean b2) => (Boolean (b1 <> b2), s2)
                            | (Record f1, Eq, Record f2) => (Boolean (f1 = f2), s2)
                            | (Record f1, NEQ, Record f2) => (Boolean (not (f1 = f2)), s2)
                            | _ => raise Fail ("Tipo incompatibile nelle operazioni: valori ricevuti " ^ printexp v1 ^ " " ^ printexp v2)
                    end
                | If (e1, e2, e3) =>
                    let val (v1, s1) = eval'_cbn (e1, s)
                    in case v1 of
                        Boolean true => eval'_cbn (e2, s1)
                        | Boolean false => eval'_cbn (e3, s1)
                        | _ => raise Fail ("La condizione dell'if deve essere booleana, valore: " ^ printexp v1)
                    end
                | Deref l => (case lookup (s, l) of SOME n => (Integer n, s) | NONE => raise Fail ("Locazione non definita: " ^ l))
                | Assign (l, e) =>
                    let val (v, s1) = eval'_cbn (e, s)
                    in case v of
                        Integer n => (case update (s1, (l, n)) of SOME s' => (Skip, s') | NONE => raise Fail ("Impossibile aggiornare la locazione: " ^ l))
                        | _ => raise Fail "Solo valori interi possono essere assegnati"
                    end
                | Seq (e1, e2) => let val (_, s1) = eval'_cbn (e1, s) in eval'_cbn (e2, s1) end
                | While (e1, e2) => let val (v1, s1) = eval'_cbn (e1, s) in case v1 of Boolean true => let val (_, s2) = eval'_cbn (e2, s1) in eval'_cbn (While(e1,e2), s2) end | Boolean false => (Skip, s1) | _ => raise Fail "La condizione del while deve essere booleana" end
                | Choice (e1, e2) => if rand() < 0.5 then eval'_cbn (e1, s) else eval'_cbn (e2, s)
                | Parallel (e1, e2) => let val (_, s1) = eval'_cbn (e1, s) val (_, s2) = eval'_cbn (e2, s1) in (Skip, s2) end
                | Await (e1, e2) => eval_await (e1, e2, s, eval'_cbn)
                | Var x => raise Fail ("Variabile non definita: " ^ x)
                | Fn (x, t, e) => (Fn (x, t, e), s)
                | App (e1, e2) =>
                    let val (v1, s1) = eval'_cbn (e1, s)
                    in case v1 of
                        (* In CBN non valutiamo e2: sostituiamo l'espressione e poi valutiamo il corpo *)
                        Fn (x, t, body) =>
                        eval'_cbn (subst e2 x body, s1)
                        | _ => raise Fail ("Applicazione non su funzione: " ^ printexp v1)
                    end
                | AppCBN (e1, e2) =>
                    let val (v1, s1) = eval'_cbn (e1, s)
                    in case v1 of
                        Fn (x, t, body) => eval'_cbn (subst e2 x body, s1)
                        | _ => raise Fail ("Applicazione CBN non su funzione: " ^ printexp v1)
                    end
                | Record fields => 
                    let fun eval_fields [] st acc = (Record (rev acc), st)
                        | eval_fields ((l,e)::rest) st acc = let val (v, st') = eval'_cbn (e, st) in eval_fields rest st' ((l,v)::acc) end
                    in eval_fields fields s [] end
                | Proj (lab, e) => let val (v, s') = eval'_cbn (e, s) in case v of Record fields => let fun find [] = raise Fail ("Label non trovata nella proiezione big-step: " ^ lab) | find ((l,v)::rest) = if l = lab then v else find rest in (find fields, s') end | _ => raise Fail ("Proiezione su espressione non-record: " ^ printexp v) end
                | Let (x, t, e1, e2) => let val (v1, s1) = eval'_cbn (e1, s) in eval'_cbn (subst v1 x e2, s1) end
                | LetCBN (x, t, e1, e2) => eval'_cbn (subst e1 x e2, s)
                | Fix e =>
                    (* CBN: fix e => e (fix e) *)
                    eval'_cbn (App (e, Fix e), s)
                | Rec (f, b) =>
                    (* rec f.B = fix b ; si aspetta che b sia già una funzione correttamente annotata *)
                    eval'_cbn (Fix b, s)
                | FixV e =>
                    (* CBN: trattiamo fix_v in modo simile a fix sotto la semantica call-by-name: valutazione lazy *)
                    eval'_cbn (App (e, FixV e), s)
                | RecV (f, b) =>
                    (* rec_v f.B = fix_v b ; si aspetta che b sia già una funzione correttamente annotata *)
                    eval'_cbn (FixV b, s)
                | Cast (t, e) => 
                    let val (v, s1) = eval'_cbn (e, s) in (
                        case (t, v) of 
                            (RecordType targetFields, Record srcFields) => 
                                let fun find_field [] lab = NONE 
                                    | find_field ((l,v)::rest) lab = if l = lab then SOME v else find_field rest lab 
                                    fun build [] acc = (Record (rev acc), s1) 
                                        | build ((lab, treq)::rest) acc = (
                                            case find_field srcFields lab of 
                                                SOME fv => (
                                                    case arg_type_of_value fv of 
                                                        SOME tv => 
                                                            if subtype tv treq then build rest ((lab, fv)::acc) 
                                                            else 
                                                                raise Fail (
                                                                    "Runtime: downcast fallito per campo '" ^ lab ^ "': atteso tipo " ^ (type_name treq) ^ ", ma ottenuto " ^ (type_name tv) ^ ". Valore sorgente del campo: " ^ printexp fv ^ ". Tipo target richiesto: " ^ (type_name t) ^ "."
                                                                )
                                                        | NONE => raise Fail (
                                                            "Runtime: downcast fallito per campo '" ^ lab ^ "': tipo del campo sorgente non riconosciuto. Valore sorgente del campo: " ^ printexp fv ^ "."
                                                        )
                                                )
                                                | NONE => (
                                                    let val srcTypeStr = (
                                                        case arg_type_of_value (Record srcFields) of 
                                                            SOME st => type_name st 
                                                            | NONE => "sconosciuto"
                                                    ) in 
                                                        raise Fail (
                                                            "Runtime: downcast fallito: il valore runtime non contiene il campo '" ^ lab ^ "' richiesto dal tipo target " ^ (type_name t) ^ " (valore sorgente: " ^ srcTypeStr ^ ")"
                                                        ) 
                                                    end
                                                )
                                        ) in build targetFields [] 
                                    end 
                                    | (_, _) => (
                                        case (t, v) of 
                                            (Arrow (argT, resT), Fn (_, srcParamT, _)) => (
                                                if subtype argT srcParamT then (v, s1) 
                                                else 
                                                    raise Fail (
                                                        "Runtime: downcast fallito a tipo " ^ (type_to_string t) ^ ": parametro incompatibile. Il valore sorgente è una funzione con parametro " ^ (type_to_string srcParamT) ^ ", ma il contesto richiede una funzione che accetti " ^ (type_to_string argT) ^ ".\n" ^ "Per la controvarianza degli argomenti serve: " ^ (type_to_string argT) ^ " <: " ^ (type_to_string srcParamT)
                                                    )
                                            ) 
                                            | _ => 
                                                if value_has_type v t then (v, s1) 
                                                else (
                                                    let val srcTypeStr = (
                                                        case arg_type_of_value v of 
                                                            SOME st => type_to_string st 
                                                            | NONE => "sconosciuto"
                                                    ) 
                                                    in 
                                                        raise Fail (
                                                            "Runtime: downcast fallito a tipo " ^ (type_to_string t) ^ " da tipo " ^ srcTypeStr ^ ".\nValore sorgente: " ^ value_to_string v ^ ".\nControllo fallito: il valore runtime non è compatibile con il tipo target."
                                                        ) 
                                                    end
                                                )
                                    )
                    ) 
                    end
        in eval'_cbn end
end;
