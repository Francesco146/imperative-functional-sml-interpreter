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
                    Boolean true => evaluator (body, s1)
                    | Boolean false =>
                    (* Nota: in una vera semantica big step, dovremmo divergere qui, ma per praticità, limitiamo le iterazioni *)
                        let
                            val max_iterations = 100
                            fun try_await (0, state) = (println_colored yellow "⚠️  Await timeout: raggiunto limite massimo di tentativi"; (Skip, state))
                                | try_await (n, state) =
                                    let
                                        val (v, state') = eval_cond (cond, state)
                                    in
                                        case v of
                                            Boolean true => evaluator (body, state')
                                            | Boolean false => try_await (n-1, state')
                                            | _ => raise Fail ("La guardia dell'await deve essere booleana: " ^ printexp v)
                                    end
                        in try_await (max_iterations, s1) end
                    | _ => raise Fail ("La guardia dell'await deve essere booleana: " ^ printexp v1)
            end
        end

    val eval =
        let
            fun eval' (exp, s) =
            case exp of
                Integer n => (Integer n, s)
                | Boolean b => (Boolean b, s)
                | Skip => (Skip, s)
                | Not e =>
                    let
                        val (v, s1) = eval' (e, s)
                    in
                        case v of
                            Boolean b => (Boolean (not b), s1)
                            | _ => raise Fail ("La not richiede una booleana: " ^ printexp v)
                    end
                | Op (e1, opr, e2) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                        val (v2, s2) = eval' (e2, s1)
                    in
                        case (v1, opr, v2) of
                            (* Aritmetica *)
                            (Integer n1, Plus, Integer n2) => (Integer (n1 + n2), s2)
                            | (Integer n1, Minus, Integer n2) => (Integer (n1 - n2), s2)
                            | (Integer n1, Times, Integer n2) => (Integer (n1 * n2), s2)
                            | (Integer n1, Div, Integer n2) => if n2 = 0 then raise Fail "Runtime: divisione per zero" else (Integer (n1 div n2), s2)
                            | (Integer n1, Mod, Integer n2) => if n2 = 0 then raise Fail "Runtime: modulo per zero" else (Integer (n1 mod n2), s2)
                            (* Comparazioni *)
                            | (Integer n1, Eq, Integer n2) => (Boolean (n1 = n2), s2)
                            | (Integer n1, NEQ, Integer n2) => (Boolean (n1 <> n2), s2)
                            | (Integer n1, LT, Integer n2) => (Boolean (n1 < n2), s2)
                            | (Integer n1, LTEQ, Integer n2) => (Boolean (n1 <= n2), s2)
                            | (Integer n1, GT, Integer n2) => (Boolean (n1 > n2), s2)
                            | (Integer n1, GTEQ, Integer n2) => (Boolean (n1 >= n2), s2)
                            (* Operazioni booleane *)
                            | (Boolean b1, And, Boolean b2) => (Boolean (b1 andalso b2), s2)
                            | (Boolean b1, Or, Boolean b2) => (Boolean (b1 orelse b2), s2)
                            (* Uguaglianza strutturale per bool e record *)
                            | (Boolean b1, Eq, Boolean b2) => (Boolean (b1 = b2), s2)
                            | (Boolean b1, NEQ, Boolean b2) => (Boolean (b1 <> b2), s2)
                            | (Record f1, Eq, Record f2) => (Boolean (f1 = f2), s2)
                            | (Record f1, NEQ, Record f2) => (Boolean (not (f1 = f2)), s2)
                            | _ => raise Fail ("Tipo incompatibile nelle operazioni: valori ricevuti " ^ printexp v1 ^ " e " ^ printexp v2)
                    end
                | If (e1, e2, e3) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                    in
                        case v1 of
                            Boolean true => eval' (e2, s1)
                            | Boolean false => eval' (e3, s1)
                            | _ => raise Fail ("La condizione dell'if deve essere booleana, valore: " ^ printexp v1)
                    end
                | Deref l =>
                    (case lookup (s, l) of
                    SOME n => (Integer n, s)
                    | NONE => raise Fail ("Locazione non definita: " ^ l))
                | Assign (l, e) =>
                    let
                        val (v, s1) = eval' (e, s)
                    in
                    case v of
                        Integer n =>
                        (case update (s1, (l, n)) of
                            SOME s' => (Skip, s')
                        | NONE => raise Fail ("Impossibile aggiornare la locazione: " ^ l))
                    | _ => raise Fail "Solo valori interi possono essere assegnati"
                    end
                | Seq (e1, e2) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                    in
                        eval' (e2, s1)
                    end
                | While (e1, e2) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                    in
                        case v1 of
                            Boolean true =>
                                let
                                    val (_, s2) = eval' (e2, s1)
                                in
                                    eval' (While (e1, e2), s2)
                                end
                            | Boolean false => (Skip, s1)
                            | _ => raise Fail ("La condizione del while deve essere booleana, valore: " ^ printexp v1)
                    end
                | Choice (e1, e2) =>
                    if rand() < 0.5 then eval' (e1, s) else eval' (e2, s)
                | Parallel (e1, e2) =>
                    (* L'implementazione in big step non cattura la vera concorrenza, ma fornisce una delle possibili esecuzioni sequenziali *)
                    let
                        (* In questo caso facciamo prima e1 e poi e2 *)
                        val (v1, s1) = eval' (e1, s)
                        val (v2, s2) = eval' (e2, s1)
                    in
                        (Skip, s2)
                    end
                | Await (e1, e2) => eval_await (e1, e2, s, eval')
                | Var x => raise Fail ("Variabile non definita: " ^ x)
                | Fn (x, t, e) => (Fn (x, t, e), s)  (* Functions are values *)
                | App (e1, e2) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                    in
                        case v1 of
                            Fn (x, t, body) =>
                                let
                                    val (v2, s2) = eval' (e2, s1)
                                in (
                                    case check_and_apply_fn_value (Fn (x, t, body), v2, s2) of
                                        SOME (e', s') => eval' (e', s')
                                        | NONE => raise Fail "Errore interno nella aplicazione"
                                )
                                end
                            | _ => raise Fail ("Applicazione non su funzione: " ^ printexp v1)
                    end
                | AppCBN (e1, e2) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                    in
                        case v1 of
                            Fn (x, t, body) => eval' (subst e2 x body, s1)
                            | _ => raise Fail ("Applicazione CBN non su funzione (big-step CBV evaluator): " ^ printexp v1)
                    end
                | Record fields =>
                    (* Valuta i campi in ordine big-step (da sinistra a destra) *)
                    let
                        fun eval_fields [] st acc = (Record (rev acc), st)
                            | eval_fields ((l,e)::rest) st acc =
                                let val (v, st') = eval' (e, st)
                                in eval_fields rest st' ((l,v)::acc) end
                    in
                        eval_fields fields s []
                    end
                | Proj (lab, e) =>
                    let
                        val (v, s') = eval' (e, s)
                    in (
                        case v of
                            Record fields => (
                                let
                                    fun find [] = raise Fail ("Label non trovata nella proiezione big-step: " ^ lab)
                                    | find ((l,v)::rest) = if l = lab then v else find rest
                                in (find fields, s') end
                            )
                            | _ => raise Fail ("Proiezione su espressione non-record: " ^ printexp v)
                        )
                    end
                | Let (x, t, e1, e2) =>
                    let
                        val (v1, s1) = eval' (e1, s)
                    in
                        (* Adattiamo il valore v1 al tipo dichiarato t prima di sostituire. *)
                        let val vcast = value_cast_to_type (t, v1) in eval' (subst vcast x e2, s1) end
                    end
                | LetCBN (x, t, e1, e2) =>
                    (* Anche nel valutatore CBV big-step copriamo il caso LetCBN per esaustività; qui falliamo
                    perché LetCBN rappresenta una semantica diversa (non valuta e1 prima di sostituire). *)
                    raise Fail "LetCBN incontrato nel valutatore CBV big-step (caso non gestito qui)"
                | Cast (t, e) =>
                    let
                        val (v, s1) = eval' (e, s)
                    in (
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
                                                        val srcTypeStr = (case arg_type_of_value (Record srcFields) of SOME st => type_name st | NONE => "sconosciuto")
                                                    in
                                                        raise Fail ("Runtime: downcast fallito: il valore runtime non contiene il campo '" ^ lab ^ "' richiesto dal tipo target " ^ (type_name t) ^ " (valore sorgente: " ^ srcTypeStr ^ ")")
                                                    end
                                                )
                                        )
                                in build targetFields [] end
                            | (_, _) => (
                                (* Se il target è una freccia e la sorgente è una funzione, forniamo messaggio specifico *)
                                (case (t, v) of
                                    (Arrow (argT, resT), Fn (_, srcParamT, _)) => (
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
                | Fix e =>
                    (* CBV big-step: espandi il fix creando un wrapper il cui tipo di parametro è il tipo di parametro interno
                       dell'argomento della funzione (T1 in (T1->T2) -> (T1->T2)).
                       Se e non è ancora un valore funzione, valutalo prima. *)
                    let
                        val (ve, s1) = eval' (e, s)
                    in
                        (case ve of
                            Fn (_, Arrow (argT, resT), body) => (
                                (* il corpo body dovrebbe essere una funzione Fn(_, innerParamT, _). Preferisci innerParamT quando disponibile. *)
                                case body of
                                    Fn (_, innerParamT, _) =>
                                        let val z = fresh_name "_x"
                                            val wrapper = Fn (z, innerParamT, App (Fix e, Var z))
                                        in eval' (App (ve, wrapper), s1) end
                                  | _ =>
                                        let val z = fresh_name "_x"
                                            val wrapper = Fn (z, argT, App (Fix e, Var z))
                                        in eval' (App (ve, wrapper), s1) end
                            )
                          | _ => raise Fail ("Runtime: il fix si aspetta un valore funzione, ottenuto: " ^ printexp ve)
                        )
                    end
                | FixV e =>
                    (* CBV-safe fixv: valuta e ad un valore funzione e usa il tipo di parametro interno per il wrapper *)
                    let
                        val (ve, s1) = eval' (e, s)
                    in
                        (case ve of
                            Fn (_, Arrow (argT, resT), body) => (
                                case body of
                                    Fn (_, innerParamT, _) =>
                                        let val z = fresh_name "_x"
                                            val wrapper = Fn (z, innerParamT, App (FixV e, Var z))
                                        in eval' (App (ve, wrapper), s1) end
                                  | _ =>
                                        let val z = fresh_name "_x"
                                            val wrapper = Fn (z, argT, App (FixV e, Var z))
                                        in eval' (App (ve, wrapper), s1) end
                            )
                          | _ => raise Fail ("Runtime: fixv expects a funzione valore, ottenuto: " ^ printexp ve)
                        )
                    end
                | Rec (f, b) =>
                    (* Espandi rec in Fix b; b dovrebbe avere le annotazioni corrette *)
                    eval' (Fix b, s)
                | RecV (f, b) =>
                    eval' (FixV b, s)
        in
            eval'
        end

end;
