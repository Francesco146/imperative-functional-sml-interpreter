(* Valutatore Big-step CBV *)

(* La semantica big step operazionale valuta l'espressione in un solo passo, restituendo il risultato finale *)
(* (exp, mem) => (val, mem') *)
(* Semantica Operazionale Big Step *)

structure BigStepCBV = struct
    (* Funzione ausiliaria separata per implementare l'attesa attiva per Await, condivisa
    da entrambi i valutatori big-step (CBV e CBN). *)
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
                    (* Nota: in una vera semantica big step, dovremmo divergere qui, ma per praticità, limitiamo le iterazioni *)
                        let
                            val max_iterations = 100
                            fun try_await (0, state) = (println_colored yellow "⚠️  Await timeout: raggiunto limite massimo di tentativi"; (Syntax.Skip, state))
                                | try_await (n, state) =
                                    let
                                        val (v, state') = eval_cond (cond, state)
                                    in
                                        case v of
                                            Syntax.Boolean true => evaluator (body, state')
                                            | Syntax.Boolean false => try_await (n-1, state')
                                            | _ => raise Fail "La guardia dell'await deve essere booleana"
                                    end
                        in try_await (max_iterations, s1) end
                    | _ => raise Fail "La guardia dell'await deve essere booleana"
            end
        end

    val eval =
        let
            fun eval' (exp, s) =
            case exp of
                Syntax.Integer n => (Syntax.Integer n, s)
                | Syntax.Boolean b => (Syntax.Boolean b, s)
                | Syntax.Skip => (Syntax.Skip, s)
                | Syntax.Op (e1, opr, e2) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                        val (v2, s2) = eval' (e2, s1)
                    in
                        case (v1, opr, v2) of
                            (Syntax.Integer n1, Syntax.Plus, Syntax.Integer n2) => (Syntax.Integer (n1 + n2), s2)
                            | (Syntax.Integer n1, Syntax.GTEQ, Syntax.Integer n2) => (Syntax.Boolean (n1 >= n2), s2)
                            | _ => raise Fail "Tipo incompatibile nelle operazioni"
                    end
                | Syntax.If (e1, e2, e3) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                    in
                        case v1 of
                            Syntax.Boolean true => eval' (e2, s1)
                            | Syntax.Boolean false => eval' (e3, s1)
                            | _ => raise Fail "La condizione dell'if deve essere booleana"
                    end
                | Syntax.Deref l =>
                    (case lookup (s, l) of
                    SOME n => (Syntax.Integer n, s)
                    | NONE => raise Fail ("Locazione non definita: " ^ l))
                | Syntax.Assign (l, e) =>
                    let
                        val (v, s1) = eval' (e, s)
                    in
                    case v of
                        Syntax.Integer n =>
                        (case update (s1, (l, n)) of
                            SOME s' => (Syntax.Skip, s')
                        | NONE => raise Fail ("Impossibile aggiornare la locazione: " ^ l))
                    | _ => raise Fail "Solo valori interi possono essere assegnati"
                    end
                | Syntax.Seq (e1, e2) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                    in
                        eval' (e2, s1)
                    end
                | Syntax.While (e1, e2) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                    in
                        case v1 of
                            Syntax.Boolean true =>
                                let
                                    val (_, s2) = eval' (e2, s1)
                                in
                                    eval' (Syntax.While (e1, e2), s2)
                                end
                            | Syntax.Boolean false => (Syntax.Skip, s1)
                            | _ => raise Fail "La condizione del while deve essere booleana"
                    end
                | Syntax.Choice (e1, e2) =>
                    if rand() < 0.5 then eval' (e1, s) else eval' (e2, s)
                | Syntax.Parallel (e1, e2) =>
                    (* L'implementazione in big step non cattura la vera concorrenza, ma fornisce una delle possibili esecuzioni sequenziali *)
                    let
                        (* In questo caso facciamo prima e1 e poi e2 *)
                        val (v1, s1) = eval' (e1, s)
                        val (v2, s2) = eval' (e2, s1)
                    in
                        (Syntax.Skip, s2)
                    end
                | Syntax.Await (e1, e2) => eval_await (e1, e2, s, eval')
                | Syntax.Var x => raise Fail ("Variabile non definita: " ^ x)
                | Syntax.Fn (x, t, e) => (Syntax.Fn (x, t, e), s)  (* Functions are values *)
                | Syntax.App (e1, e2) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                    in
                        case v1 of
                            Syntax.Fn (x, t, body) =>
                                let
                                    val (v2, s2) = eval' (e2, s1)
                                in (
                                    case check_and_apply_fn_value (Syntax.Fn (x, t, body), v2, s2) of
                                        SOME (e', s') => eval' (e', s')
                                        | NONE => raise Fail "Errore interno nella aplicazione"
                                )
                                end
                            | _ => raise Fail "Applicazione non su funzione"
                    end
                | Syntax.AppCBN (e1, e2) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                    in
                        case v1 of
                            Syntax.Fn (x, t, body) => eval' (subst e2 x body, s1)
                            | _ => raise Fail "Applicazione CBN non su funzione (big-step CBV evaluator)"
                    end
                | Syntax.Record fields =>
                    (* Valuta i campi in ordine big-step (da sinistra a destra) *)
                    let
                        fun eval_fields [] st acc = (Syntax.Record (rev acc), st)
                            | eval_fields ((l,e)::rest) st acc =
                                let val (v, st') = eval' (e, st)
                                in eval_fields rest st' ((l,v)::acc) end
                    in
                        eval_fields fields s []
                    end
                | Syntax.Proj (lab, e) =>
                    let
                        val (v, s') = eval' (e, s)
                    in (
                        case v of
                            Syntax.Record fields => (
                                let
                                    fun find [] = raise Fail ("Label non trovata nella proiezione big-step: " ^ lab)
                                    | find ((l,v)::rest) = if l = lab then v else find rest
                                in (find fields, s') end
                            )
                            | _ => raise Fail "Proiezione su espressione non-record"
                        )
                    end
                | Syntax.Let (x, t, e1, e2) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                    in
                        (* Adattiamo il valore v1 al tipo dichiarato t prima di sostituire. *)
                        let val vcast = value_cast_to_type (t, v1) in eval' (subst vcast x e2, s1) end
                    end
                | Syntax.LetCBN (x, t, e1, e2) =>
                    (* Anche nel valutatore CBV big-step copriamo il caso LetCBN per esaustività; qui falliamo
                    perché LetCBN rappresenta una semantica diversa (non valuta e1 prima di sostituire). *)
                    raise Fail "LetCBN incontrato nel valutatore CBV big-step (caso non gestito qui)"
                | Syntax.Cast (t, e) =>
                    let
                        val (v, s1) = eval' (e, s)
                    in (
                        case (t, v) of
                            (RecordType targetFields, Syntax.Record srcFields) =>
                                let fun find_field [] lab = NONE
                                        | find_field ((l,v)::rest) lab = if l = lab then SOME v else find_field rest lab
                                    fun build [] acc = (Syntax.Record (rev acc), s1)
                                        | build ((lab, treq)::rest) acc = (
                                            case find_field srcFields lab of
                                                SOME fv => (
                                                    case arg_type_of_value fv of
                                                        SOME tv => 
                                                            if subtype tv treq then build rest ((lab, fv)::acc)
                                                            else (
                                                                raise Fail (
                                                                    "Runtime: downcast fallito per campo '" ^ lab ^ "': atteso tipo " ^ (type_name treq) ^ ", ma ottenuto " ^ (type_name tv) ^
                                                                    ". Valore sorgente del campo: " ^ printexp fv ^ ". Tipo target richiesto: " ^ (type_name t) ^ ".")
                                                            )
                                                    | NONE => (
                                                        raise Fail (
                                                            "Runtime: downcast fallito per campo '" ^ lab ^ "': tipo del campo sorgente non riconosciuto. Valore sorgente del campo: " ^ printexp fv ^ "."
                                                        )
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
                                in build targetFields [] end
                            | (_, _) => (
                                (* Se il target è una freccia e la sorgente è una funzione, forniamo messaggio specifico *)
                                (case (t, v) of
                                    (Arrow (argT, resT), Syntax.Fn (_, srcParamT, _)) => (
                                        if subtype argT srcParamT then (v, s1)
                                        else raise Fail ("Runtime: downcast fallito a tipo " ^ (type_to_string t) ^
                                                        ": parametro incompatibile. Il valore sorgente è una funzione con parametro " ^ (type_to_string srcParamT) ^
                                                        ", ma il contesto richiede una funzione che accetti " ^ (type_to_string argT) ^ ".\n" ^
                                                        "Per la controvarianza degli argomenti serve: " ^ (type_to_string argT) ^ " <: " ^ (type_to_string srcParamT))
                                    )
                                    | _ => if value_has_type v t then (v, s1)
                                        else (
                                            let val srcTypeStr = (case arg_type_of_value v of SOME st => type_to_string st | NONE => "sconosciuto")
                                            in raise Fail ("Runtime: downcast fallito a tipo " ^ (type_to_string t) ^ " da tipo " ^ srcTypeStr ^
                                                            ".\nValore sorgente: " ^ value_to_string v ^ ".\nControllo fallito: il valore runtime non è compatibile con il tipo target.") end
                                        )
                                )
                        )
                        )
                    end
        in
            eval'
        end

end;
