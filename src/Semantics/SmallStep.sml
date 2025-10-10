(* Regole di riduzione Small-step *)

structure SmallStep = struct
    (* Semantica Operazionale Small Step *)
    (* (exp, mem) -> (exp', mem') *)
    fun reduce (Integer n,s) = NONE  (* Gli int non si riducono *)
        | reduce (Boolean b,s) = NONE  (* I bool non si riducono *)
        | reduce (Op (e1,opr,e2),s) = (
            case (e1,opr,e2) of
                (* Aritmetica *)
                (Integer n1, Plus, Integer n2) => SOME(Integer (n1+n2), s)
                | (Integer n1, Minus, Integer n2) => SOME(Integer (n1-n2), s)
                | (Integer n1, Times, Integer n2) => SOME(Integer (n1*n2), s)
                | (Integer n1, Div, Integer n2) => if n2 = 0 then raise Fail "Runtime: divisione per zero" else SOME(Integer (n1 div n2), s)
                | (Integer n1, Mod, Integer n2) => if n2 = 0 then raise Fail "Runtime: modulo per zero" else SOME(Integer (n1 mod n2), s)
                (* Comparazioni *)
                | (Integer n1, Eq, Integer n2) => SOME(Boolean (n1 = n2), s)
                | (Integer n1, NEQ, Integer n2) => SOME(Boolean (n1 <> n2), s)
                | (Integer n1, LT, Integer n2) => SOME(Boolean (n1 < n2), s)
                | (Integer n1, LTEQ, Integer n2) => SOME(Boolean (n1 <= n2), s)
                | (Integer n1, GT, Integer n2) => SOME(Boolean (n1 > n2), s)
                | (Integer n1, GTEQ, Integer n2) => SOME(Boolean (n1 >= n2), s)
                (* Operazioni booleane *)
                | (Boolean b1, And, Boolean b2) => SOME(Boolean (b1 andalso b2), s)
                | (Boolean b1, Or, Boolean b2) => SOME(Boolean (b1 orelse b2), s)
                (* Uguaglianza strutturale per ints, bools, e records *)
                | (Boolean b1, Eq, Boolean b2) => SOME(Boolean (b1 = b2), s)
                | (Boolean b1, NEQ, Boolean b2) => SOME(Boolean (b1 <> b2), s)
                | (Record f1, Eq, Record f2) => SOME(Boolean (f1 = f2), s)
                | (Record f1, NEQ, Record f2) => SOME(Boolean (not (f1 = f2)), s)
                | (e1,opr,e2) => (
                    (* LEFT TO RIGHT *)
                    if (is_value e1) then (
                        case reduce (e2,s) of
                            SOME (e2',s') => SOME (Op(e1,opr,e2'),s')   (* Riduci operando destro se il sinistro è un valore *)
                            | NONE => NONE
                    )
                    else (
                        case reduce (e1,s) of
                            SOME (e1',s') => SOME(Op(e1',opr,e2),s')    (* Riduci operando sinistro per primo *)
                            | NONE => NONE
                    )
                )
        )
        (* Not unario *)
        | reduce (Not e, s) = (
            case e of
                Boolean b => SOME (Boolean (not b), s)
                | _ => (
                    case reduce (e, s) of
                        SOME (e', s') => SOME (Not e', s')
                        | NONE => NONE
                )
        )
        | reduce (If (e1,e2,e3),s) = (
            case e1 of
                Boolean(true) => SOME(e2,s)   (* Se la condizione è vera, scegli il ramo 'then' *)
                | Boolean(false) => SOME(e3,s)  (* Se la condizione è falsa, scegli il ramo 'else' *)
                | _ => (
                    case reduce (e1,s) of
                        SOME(e1',s') => SOME(If(e1',e2,e3),s')  (* Riduci la condizione per prima *)
                        | NONE => NONE
                )
        )
        | reduce (Deref l,s) = (
            case lookup (s,l) of
                SOME n => SOME(Integer n,s) (* Ottieni il valore alla locazione l *)
                | NONE => raise Fail ("Locazione non definita: " ^ l)
            )
        | reduce (Assign (l,e),s) = (
            case e of
                Integer n => (
                    case update (s,(l,n)) of
                        SOME s' => SOME(Skip, s')   (* Assegna valore intero alla locazione, l'assegnamento è completato e si trasforma in Skip *)
                        | NONE => raise Fail ("Impossibile aggiornare la locazione: " ^ l)
                )
                | _ => (
                    case reduce (e,s) of
                        SOME (e',s') => SOME(Assign (l,e'), s') (* Riduci l'espressione per prima *)
                        | NONE => NONE
                )
        )
        | reduce (While (e1,e2),s) = SOME(If(e1,Seq(e2,While(e1,e2)),Skip),s) (* Riscrive while come if-then-else *)
        (* NOTA: La riduzione di While usa la regola standard di riscrittura:
        while e1 do e2 ≡ if e1 then (e2; while e1 do e2) else skip *)
        | reduce (Skip,s) = NONE  (* Skip non si riduce *)
        | reduce (Seq (e1,e2),s) = (
            case e1 of
                Skip => SOME(e2,s)  (* Prima espressione completata, passa alla seconda *)
                | _ => (
                    case reduce (e1,s) of
                        SOME (e1',s') => SOME(Seq (e1',e2), s') (* Riduci la prima espressione *)
                        | NONE => NONE
                )
        )
        | reduce (Choice(e1, e2), s) = (  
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
        | reduce (Parallel(e1, e2), s) = (
            (* Scelta multi thread, i processi sono eseguiti tutti *)
            case e1 of
                Skip => SOME(e2, s)  (* Primo processo completato, continua con il secondo *)
                | _ => (
                    case e2 of
                        Skip => SOME(e1, s)  (* Secondo processo completato, continua con il primo *)
                        | _ => case(reduce(e1, s), reduce(e2, s)) of
                                    (SOME(e1', s1'), SOME(e2', s2')) =>
                                        (* Per favorire un processo, si può alterare la probabilità
                                        if rand() < 0.8 then SOME(Parallel(e1', e2), s1')  (* Favorisce il primo processo con probabilità 80% *)
                                        Per simulare un modello a turni, si potrebbe memorizzare il processo appena eseguito e favorire l'altro *)
                                        if rand() < 0.5 then SOME(Parallel(e1', e2), s1')  (* Riduci non-deterministicamente il primo processo *)
                                                        else SOME(Parallel(e1, e2'), s2')  (* Riduci non-deterministicamente il secondo processo *)
                                    (* In questi casi scegli sempre quello non in deadlock *)
                                    |(SOME(e1', s1'), NONE) => SOME(Parallel(e1', e2), s1')  (* Solo il primo processo può ridursi *)
                                    |(NONE, SOME(e2', s2')) => SOME(Parallel(e1, e2'), s2')  (* Solo il secondo processo può ridursi *)
                                    |(NONE, NONE) => NONE  (* Nessun processo può ridursi *)
                )
        )
        | reduce(Await(e1, e2), s) =
            (* Funzione ausiliaria per valutare completamente un'espressione fino a un valore *)
            let fun evaluate(e, s) = case reduce(e, s) of
                                        NONE => (e, s)
                                        | SOME(e', s') => evaluate(e', s')
            in (
                case evaluate(e1, s) of
                    (* Vi è busy waiting, quindi si aspetta che e1 diventi true *)
                    (Boolean true, s') => (
                        (* Se la condizione è vera, posso provare ad eseguire il blocco protetto *)
                        case evaluate(e2, s') of
                            (Skip, s'') => SOME(Skip, s'')  (* Blocco protetto completato, ovvero e2 va direttamente a Skip *)
                            | _ => SOME(Await(e1, e2), s)  (* Blocco protetto bloccato, riprova *)
                    )
                    | (Boolean false, s') => SOME(Await(e1, e2), s)  (* Condizione falsa, riprova *)
                    | _ => NONE  (* Condizione non booleana *)
            )
            end
        (* L'await garantisce l'atomicità valutando completamente e2 solo quando e1 è vera.
        La semantica garantisce che o tutto e2 viene eseguito o niente di esso, senza interleaving *)
        (* Per implementare un timeout sull'await, si potrebbe aggiungere un contatore
        e dopo un certo numero di tentativi falliti, permettere l'esecuzione di altri processi *)
        | reduce (Var x, s) = NONE (* Le variabili non si riducono da sole *)
        | reduce (Fn (x, t, e), s) = NONE (* Le funzioni sono valori e non si riducono *)
        | reduce (Cast (t, e), s) = (
            if is_value e then (
                (* controllo dinamico e taglio dei campi extra per i target record *)
                case (t, e) of
                    (RecordType targetFields, Record srcFields) => (
                        let fun find_field [] lab = NONE
                                    | find_field ((l,v)::rest) lab = if l = lab then SOME v else find_field rest lab
                        (* build restituisce SOME(record) se tutto ok, altrimenti solleva Fail*)
                            fun build [] acc = SOME (Record (rev acc))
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
                                                    val srcTypeStr = (case arg_type_of_value (Record srcFields) of SOME st => type_name st | NONE => "sconosciuto")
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
                                (Arrow (argT, resT), Fn (_, srcParamT, _)) => (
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
                                            Fn (_, p, _) => "funzione con parametro " ^ (type_name p)
                                            | Record flds => (case arg_type_of_value e of SOME st => type_name st | NONE => "record(non riconosciuto)")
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
                        SOME (e', s') => SOME (Cast (t, e'), s')
                    | NONE => NONE
                )
            )
        | reduce (App (e1, e2), s) = (
            case e1 of
                Fn (x, t, body) =>
                    if is_value e2 then 
                        check_and_apply_fn_value (Fn (x, t, body), e2, s)
                    else (
                        case reduce (e2, s) of 
                            SOME (e2', s') => SOME (App (Fn (x, t, body), e2'), s') 
                            | NONE => NONE
                    )
                | _ => (
                    case reduce (e1, s) of
                        SOME (e1', s') => SOME (App (e1', e2), s')
                        | NONE => NONE
                    )
        )
        | reduce (AppCBN (e1, e2), s) = (
            case e1 of
                Fn (x, t, body) =>
                    (* CBN: non valutiamo e2, sostituiamo direttamente l'espressione nel corpo *)
                    SOME (subst e2 x body, s)
            | _ => (
                    case reduce (e1, s) of
                        SOME (e1', s') => SOME (AppCBN (e1', e2), s')
                    | NONE => NONE
                )
        )
        | reduce (Record fields, s) = (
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
                    [] => SOME (Record [], s)
                    | _ => (
                        (* Proviamo a valutare il campo non-valore più a sinistra delegando a reduce_fields. *)
                        let fun aux acc [] = NONE
                            | aux acc ((lab,e)::rest) =
                            if is_value e then aux (acc @ [(lab,e)]) rest
                            else (
                                case reduce (e,s) of
                                    SOME (e', s') => SOME (Record (acc @ [(lab,e')] @ rest), s')
                                    | NONE => NONE
                            )
                        in aux [] fields end
                    )
            end
        )
        | reduce (Proj (lab, e), s) = (
            case e of
                Record fields => (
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
                            SOME (e', s') => SOME (Proj (lab, e'), s')
                        | NONE => NONE
                    )
        )
        | reduce (Let (x, t, e1, e2), s) =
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
                        SOME (e1', s') => SOME (Let (x, t, e1', e2), s')
                        | NONE => NONE
                )

        | reduce (LetCBN (x, t, e1, e2), s) =
            (* Call-by-name: sostituiamo l'espressione e1 direttamente in e2 senza valutarla *)
            SOME (subst e1 x e2, s)

        (* Fixpoint (CBN): fix e -> e (fix e) *)
        | reduce (Fix e, s) = (
            (* Usa un'applizaione call-by-name quando espandiamo Fix in modo che l'argomento
               non venga valutato prima. Questo mantiene la semantica coerente con CBN *)
            SOME (AppCBN (e, Fix e), s)
        )

        (* Fixpoint CBV-sicura: fixv e -> e (\z. (fixv e) z) *)
        | reduce (FixV e, s) = (
            (* CBV-sicura: valuta e fino a che è un valore di funzione, poi sintetizza il wrapper
               con il tipo di parametro corretto preso dai parametri della funzione Types.Arrow(argT,resT).
               Se e non è ancora un valore, riduci prima e. *)
            case e of
                Fn (_, Types.Arrow (argT, resT), _) => (
                    let
                        val z = fresh_name "_x"
                        val recval = Fn (z, argT, App (FixV e, Var z))
                    in SOME (App (e, recval), s) end
                )
                | _ => (
                    (* Se e non è un valore, riduci prima e. Se è un valore ma non è una funzione tipizzata correttamente,
                       solleva un Fail perché non possiamo sintetizzare un wrapper tipizzato. *)
                    if is_value e then
                        raise Fail "Runtime: fixv si aspetta una funzione il cui parametro ha tipo freccia"
                    else (
                        case reduce (e, s) of
                            SOME (e', s') => SOME (FixV e', s')
                          | NONE => NONE
                    )
                )
        )

    (* Rec e RecV sono zucchero sintattico: rec f.B = fix (\f. B) e similmente per la variante CBV *)
    | reduce (Rec (f, b), s) = SOME (Fix b, s)
    | reduce (RecV (f, b), s) = SOME (FixV b, s)

    (* Valuta un'espressione a un valore applicando ripetutamente reduce *)
    (* Semantica Operazionale Small Step *)
    (* Aggiungiamo un limite configurabile alle iterazioni per evitare divergenze infinite dovute a fixpoints
       L'utente richiede di lanciare un errore dopo un numero massimo di iterazioni *)
    val max_evaluate_iterations = ref 1000

    fun set_max_iterations n = max_evaluate_iterations := n

    fun evaluate_iter (0, e, s) = raise Fail ("Runtime: superato il numero massimo di iterazioni (" ^ Int.toString (!max_evaluate_iterations) ^ ") nella valutazione (possible divergence). Espressione sospetta: " ^ printexp e)
      | evaluate_iter (n, e, s) = (
            case reduce (e,s) of
                NONE => (e,s)
                | SOME (e', s') => evaluate_iter (n-1, e', s')
        )

    fun evaluate (e,s) = evaluate_iter (!max_evaluate_iterations, e, s)

    (* Esporta il setter per i test *)
    val _ = set_max_iterations
end;
