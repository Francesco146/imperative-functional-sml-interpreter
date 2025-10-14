(* Inferenza dei tipi *)

structure TypeChecker = struct
    (* Funzione di inferenza del tipo *)
    fun infertype' varGamma locGamma (Syntax.Integer n) = SOME Types.int
        | infertype' varGamma locGamma (Syntax.Boolean b) = SOME Types.bool
        | infertype' varGamma locGamma (Syntax.Op (e1,opr,e2)) = (
            case (infertype' varGamma locGamma e1, opr, infertype' varGamma locGamma e2) of
                (SOME Types.int, Syntax.Plus, SOME Types.int) => SOME Types.int  (* L'addizione richiede interi, restituisce intero *)
                | (SOME Types.int, Syntax.Minus, SOME Types.int) => SOME Types.int
                | (SOME Types.int, Syntax.Times, SOME Types.int) => SOME Types.int
                | (SOME Types.int, Syntax.Div, SOME Types.int) => SOME Types.int
                | (SOME Types.int, Syntax.Mod, SOME Types.int) => SOME Types.int
                (* Comparazione su ints *)
                | (SOME Types.int, Syntax.LT, SOME Types.int) => SOME Types.bool
                | (SOME Types.int, Syntax.LTEQ, SOME Types.int) => SOME Types.bool
                | (SOME Types.int, Syntax.GT, SOME Types.int) => SOME Types.bool
                | (SOME Types.int, Syntax.GTEQ, SOME Types.int) => SOME Types.bool  (* Il confronto richiede interi, restituisce booleano *)
                (* Uguaglianza / disuguaglianza: ints e bools e records (strutturale) *)
                | (SOME Types.int, Syntax.Eq, SOME Types.int) => SOME Types.bool
                | (SOME Types.int, Syntax.NEQ, SOME Types.int) => SOME Types.bool
                | (SOME Types.bool, Syntax.Eq, SOME Types.bool) => SOME Types.bool
                | (SOME Types.bool, Syntax.NEQ, SOME Types.bool) => SOME Types.bool
                | (SOME (Types.RecordType f1), Syntax.Eq, SOME (Types.RecordType f2)) => if f1 = f2 then SOME Types.bool else NONE
                | (SOME (Types.RecordType f1), Syntax.NEQ, SOME (Types.RecordType f2)) => if f1 = f2 then SOME Types.bool else NONE
                (* Operatori booleani *)
                | (SOME Types.bool, Syntax.And, SOME Types.bool) => SOME Types.bool
                | (SOME Types.bool, Syntax.Or, SOME Types.bool) => SOME Types.bool
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.Not e) = (
            case infertype' varGamma locGamma e of
                SOME Types.bool => SOME Types.bool
                | _ => NONE
        )
        | infertype' varGamma locGamma (Syntax.If (e1,e2,e3)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2, infertype' varGamma locGamma e3) of
                (SOME Types.bool, SOME t2, SOME t3) => (if t2 = t3 then SOME t2 else NONE)  (* La condizione deve essere booleana, i rami devono avere lo stesso tipo *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.Deref l) = (
            case Store.lookup (locGamma,l) of
                SOME Types.intref => SOME Types.int  (* La dereferenziazione di intref restituisce int *)
                | NONE => NONE  (* Locazione non definita *)
        )
        | infertype' varGamma locGamma (Syntax.Assign (l,e)) = (
            case (Store.lookup (locGamma,l), infertype' varGamma locGamma e) of
                (SOME Types.intref, SOME Types.int) => SOME Types.unit  (* L'assegnamento a intref richiede int, restituisce unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.Skip) = SOME Types.unit
        | infertype' varGamma locGamma (Syntax.Seq (e1,e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME Types.unit, SOME t2) => SOME t2  (* La prima espressione deve essere unit, la sequenza ha il tipo della seconda espressione *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.While (e1,e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME Types.bool, SOME Types.unit) => SOME Types.unit  (* La condizione deve essere booleana, il corpo deve essere unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.Choice(e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME Types.unit, SOME Types.unit) => SOME Types.unit  (* Entrambi i rami devono essere unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.Parallel(e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME Types.unit, SOME Types.unit) => SOME Types.unit  (* Entrambi i processi devono essere unit, restituisce unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.Await(e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME Types.bool, SOME Types.unit) => SOME Types.unit  (* La condizione deve essere booleana, il blocco protetto deve essere unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.Record fields) = (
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
                    SOME typesList => SOME (Types.RecordType typesList)
                    | NONE => NONE
            end
        )
        | infertype' varGamma locGamma (Syntax.Proj (lab, e)) = (
            case infertype' varGamma locGamma e of
                SOME (Types.RecordType fields) => (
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
        | infertype' varGamma locGamma (Syntax.Var x) = 
            Store.lookup (varGamma, x) (* Cerca il tipo della variabile nell'ambiente delle variabili *)
        | infertype' varGamma locGamma (Syntax.Fn (x, t, e)) = (
            case infertype' ((x, t)::varGamma) locGamma e of
                SOME t' => SOME (Types.Arrow (t, t'))  (* La funzione ha tipo T -> T' *)
                | NONE => NONE
        )
        | infertype' varGamma locGamma (Syntax.App (e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME (Types.Arrow (tArg, tRes)), SOME t2) => if Subtyping.subtype t2 tArg then SOME tRes else
                    (raise Fail ("Errore di tipo nell'applicazione: atteso argomento di tipo " ^ (PrintType.type_to_string tArg) ^
                                ", ma ottenuto " ^ (PrintType.type_to_string t2)))
                | (SOME t1, SOME t2) =>
                    (raise Fail ("Errore di tipo nell'applicazione: attesa una funzione ma ottenuto " ^ (PrintType.type_to_string t1)))
                | _ => NONE
        )
        | infertype' varGamma locGamma (Syntax.AppCBN (e1, e2)) = (
            (* Call-by-name: si usa il tipo statico dell'argomento non valutato *)
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME (Types.Arrow (tArg, tRes)), SOME t2) => if Subtyping.subtype t2 tArg then SOME tRes else
                    (raise Fail ("Errore di tipo nella applicazione CBN: atteso argomento di tipo " ^ (PrintType.type_to_string tArg) ^ ", ma ottenuto " ^ (PrintType.type_to_string t2)))
                | (SOME t1, SOME t2) => (raise Fail ("Errore di tipo nella applicazione CBN: attesa una funzione ma ottenuto " ^ (PrintType.type_to_string t1)))
                | _ => NONE
        )
        | infertype' varGamma locGamma (Syntax.Cast (t, e)) = (
            case infertype' varGamma locGamma e of
                SOME t' =>
                    (* downcast statico: richiede che il tipo target t sia un sottotipo del tipo statico t' (t <: t') *)
                    if Subtyping.subtype t t' then SOME t
                    else NONE
                | NONE => NONE
        )
        | infertype' varGamma locGamma (Syntax.Let (x, t, e1, e2)) = (
            case infertype' varGamma locGamma e1 of
                SOME t1 => 
                    if t = t1 then
                        infertype' ((x, t)::varGamma) locGamma e2
                    else
                        NONE
                | NONE => NONE
        )
        | infertype' varGamma locGamma (Syntax.LetCBN (x, t, e1, e2)) = (
            (* LetCBN: accettiamo il tipo statico dell'espressione legata e proseguiamo *)
            case infertype' varGamma locGamma e1 of
                SOME t1 => if t = t1 then infertype' ((x, t)::varGamma) locGamma e2 else NONE
                | NONE => NONE
        )
        (* Tipizzazione Fixpoint: (T-Fix)
           Se e : (T1 -> T2) -> (T1 -> T2) allora fix e : T1 -> T2
           Supportiamo sia Fix che FixV, e trattiamo anche Rec/RecV come zucchero sintattico per Fix/FixV.
        *)
        | infertype' varGamma locGamma (Syntax.Fix e) = (
            case infertype' varGamma locGamma e of
                SOME (Types.Arrow (Types.Arrow (t1,t2), Types.Arrow (t1',t2'))) => 
                    if t1 = t1' andalso t2 = t2' then 
                        SOME (Types.Arrow (t1,t2)) 
                    else NONE
                | _ => NONE
        )
        | infertype' varGamma locGamma (Syntax.FixV e) = (
            case infertype' varGamma locGamma e of
                SOME (Types.Arrow (Types.Arrow (t1,t2), Types.Arrow (t1',t2'))) => 
                    if t1 = t1' andalso t2 = t2' then 
                        SOME (Types.Arrow (t1,t2)) 
                    else NONE
                | _ => NONE
        )
    | infertype' varGamma locGamma (Syntax.Rec (f,b)) = infertype' varGamma locGamma (Syntax.Fix b)
    | infertype' varGamma locGamma (Syntax.RecV (f,b)) = infertype' varGamma locGamma (Syntax.FixV b)
end;
