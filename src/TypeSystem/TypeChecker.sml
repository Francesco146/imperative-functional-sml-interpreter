(* Inferenza dei tipi *)

structure TypeChecker = struct
    (* Funzione di inferenza del tipo *)
    fun infertype' varGamma locGamma (Integer n) = SOME int
        | infertype' varGamma locGamma (Boolean b) = SOME bool
        | infertype' varGamma locGamma (Op (e1,opr,e2)) = (
            case (infertype' varGamma locGamma e1, opr, infertype' varGamma locGamma e2) of
                (SOME int, Plus, SOME int) => SOME int  (* L'addizione richiede interi, restituisce intero *)
                | (SOME int, Minus, SOME int) => SOME int
                | (SOME int, Times, SOME int) => SOME int
                | (SOME int, Div, SOME int) => SOME int
                | (SOME int, Mod, SOME int) => SOME int
                (* Comparazione su ints *)
                | (SOME int, LT, SOME int) => SOME bool
                | (SOME int, LTEQ, SOME int) => SOME bool
                | (SOME int, GT, SOME int) => SOME bool
                | (SOME int, GTEQ, SOME int) => SOME bool  (* Il confronto richiede interi, restituisce booleano *)
                (* Uguaglianza / disuguaglianza: ints e bools e records (strutturale) *)
                | (SOME int, Eq, SOME int) => SOME bool
                | (SOME int, NEQ, SOME int) => SOME bool
                | (SOME bool, Eq, SOME bool) => SOME bool
                | (SOME bool, NEQ, SOME bool) => SOME bool
                | (SOME (RecordType f1), Eq, SOME (RecordType f2)) => if f1 = f2 then SOME bool else NONE
                | (SOME (RecordType f1), NEQ, SOME (RecordType f2)) => if f1 = f2 then SOME bool else NONE
                (* Operatori booleani *)
                | (SOME bool, And, SOME bool) => SOME bool
                | (SOME bool, Or, SOME bool) => SOME bool
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Not e) = (
            case infertype' varGamma locGamma e of
                SOME bool => SOME bool
                | _ => NONE
        )
        | infertype' varGamma locGamma (If (e1,e2,e3)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2, infertype' varGamma locGamma e3) of
                (SOME bool, SOME t2, SOME t3) => (if t2 = t3 then SOME t2 else NONE)  (* La condizione deve essere booleana, i rami devono avere lo stesso tipo *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Deref l) = (
            case lookup (locGamma,l) of
                SOME intref => SOME int  (* La dereferenziazione di intref restituisce int *)
                | NONE => NONE  (* Locazione non definita *)
        )
        | infertype' varGamma locGamma (Assign (l,e)) = (
            case (lookup (locGamma,l), infertype' varGamma locGamma e) of
                (SOME intref, SOME int) => SOME unit  (* L'assegnamento a intref richiede int, restituisce unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Skip) = SOME unit
        | infertype' varGamma locGamma (Seq (e1,e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME unit, SOME t2) => SOME t2  (* La prima espressione deve essere unit, la sequenza ha il tipo della seconda espressione *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (While (e1,e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME bool, SOME unit) => SOME unit  (* La condizione deve essere booleana, il corpo deve essere unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Choice(e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME unit, SOME unit) => SOME unit  (* Entrambi i rami devono essere unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Parallel(e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME unit, SOME unit) => SOME unit  (* Entrambi i processi devono essere unit, restituisce unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Await(e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME bool, SOME unit) => SOME unit  (* La condizione deve essere booleana, il blocco protetto deve essere unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Record fields) = (
            (* Controlla ogni tipo di espressione del campo in ordine e raccoglie i tipi in una lista. Assicura che le etichette siano uniche all'interno di questo record. *)
            let
                fun check [] acc = SOME (rev acc)
                | check ((l,e)::rest) acc = (
                    case infertype' varGamma locGamma e of
                        SOME t =>
                            (* controlla che l'etichetta non sia già presente in acc o rest *)
                            let fun existsLabel [] = false
                                    | existsLabel ((l',_)::xs) = (l = l') orelse existsLabel xs
                            in
                                if existsLabel acc orelse existsLabel rest then NONE
                                else check rest ((l,t)::acc)
                            end
                        | NONE => NONE
                )
            in
                case check fields [] of
                    SOME typesList => SOME (RecordType typesList)
                    | NONE => NONE
            end
        )
        | infertype' varGamma locGamma (Proj (lab, e)) = (
            case infertype' varGamma locGamma e of
                SOME (RecordType fields) => (
                    (* L'ordine dei campi è importante per l'uguaglianza dei tipi; dobbiamo trovare l'etichetta nella posizione esatta prevista dal suo RecordType. *)
                    let
                        fun find [] = NONE
                        | find ((l,t)::rest) = if l = lab then SOME t else find rest
                    in
                        find fields
                    end
                )
                | _ => NONE
        )
        | infertype' varGamma locGamma (Var x) = 
            lookup (varGamma, x) (* Cerca il tipo della variabile nell'ambiente delle variabili *)
        | infertype' varGamma locGamma (Fn (x, t, e)) = (
            case infertype' ((x, t)::varGamma) locGamma e of
                SOME t' => SOME (Arrow (t, t'))  (* The function has type T -> T' *)
                | NONE => NONE
        )
        | infertype' varGamma locGamma (App (e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME (Arrow (tArg, tRes)), SOME t2) => if subtype t2 tArg then SOME tRes else
                    (raise Fail ("Errore di tipo nella applicazione: atteso argomento di tipo " ^ (type_to_string tArg) ^
                                ", ma ottenuto " ^ (type_to_string t2)))
                | (SOME t1, SOME t2) =>
                    (raise Fail ("Errore di tipo nella applicazione: attesa una funzione ma ottenuto " ^ (type_to_string t1)))
                | _ => NONE
        )
        | infertype' varGamma locGamma (AppCBN (e1, e2)) = (
            (* Call-by-name: si usa il tipo statico dell'argomento non valutato *)
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME (Arrow (tArg, tRes)), SOME t2) => if subtype t2 tArg then SOME tRes else
                    (raise Fail ("Errore di tipo nella applicazione CBN: atteso argomento di tipo " ^ (type_to_string tArg) ^ ", ma ottenuto " ^ (type_to_string t2)))
                | (SOME t1, SOME t2) => (raise Fail ("Errore di tipo nella applicazione CBN: attesa una funzione ma ottenuto " ^ (type_to_string t1)))
                | _ => NONE
        )
        | infertype' varGamma locGamma (Cast (t, e)) = (
            case infertype' varGamma locGamma e of
                SOME t' =>
                    (* downcast statico: richiede che il tipo target t sia un sottotipo del tipo statico t' (t <: t') *)
                    if subtype t t' then SOME t
                    else NONE
                | NONE => NONE
        )
        | infertype' varGamma locGamma (Let (x, t, e1, e2)) = (
            case infertype' varGamma locGamma e1 of
                SOME t1 => 
                    if t = t1 then
                        infertype' ((x, t)::varGamma) locGamma e2
                    else
                        NONE
                | NONE => NONE
        )
        | infertype' varGamma locGamma (LetCBN (x, t, e1, e2)) = (
            (* LetCBN: accettiamo il tipo statico dell'espressione legata e proseguiamo *)
            case infertype' varGamma locGamma e1 of
                SOME t1 => if t = t1 then infertype' ((x, t)::varGamma) locGamma e2 else NONE
                | NONE => NONE
        )
        (* Fixpoint typing: (T-Fix)
           Se e : (T1 -> T2) -> (T1 -> T2) allora fix e : T1 -> T2
           Supportiamo sia Fix che FixV, e trattiamo anche Rec/RecV come zucchero sintattico per Fix/FixV.
        *)
        | infertype' varGamma locGamma (Fix e) = (
            case infertype' varGamma locGamma e of
                SOME (Arrow (Arrow (t1,t2), Arrow (t1',t2'))) => 
                    if t1 = t1' andalso t2 = t2' then 
                        SOME (Arrow (t1,t2)) 
                    else NONE
                | _ => NONE
        )
        | infertype' varGamma locGamma (FixV e) = (
            case infertype' varGamma locGamma e of
                SOME (Arrow (Arrow (t1,t2), Arrow (t1',t2'))) => 
                    if t1 = t1' andalso t2 = t2' then 
                        SOME (Arrow (t1,t2)) 
                    else NONE
                | _ => NONE
        )
    | infertype' varGamma locGamma (Rec (f,b)) = infertype' varGamma locGamma (Fix b)
    | infertype' varGamma locGamma (RecV (f,b)) = infertype' varGamma locGamma (FixV b)
end;
