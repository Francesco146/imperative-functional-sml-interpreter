(* Inferenza dei tipi *)

structure TypeChecker = struct
    (* Funzione di inferenza del tipo *)
    fun infertype' varGamma locGamma (Syntax.Integer n) = SOME int
        | infertype' varGamma locGamma (Syntax.Boolean b) = SOME bool
        | infertype' varGamma locGamma (Syntax.Op (e1,opr,e2)) = (
            case (infertype' varGamma locGamma e1, opr, infertype' varGamma locGamma e2) of
                (SOME int, Syntax.Plus, SOME int) => SOME int  (* L'addizione richiede interi, restituisce intero *)
                | (SOME int, Syntax.GTEQ, SOME int) => SOME bool  (* Il confronto richiede interi, restituisce booleano *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.If (e1,e2,e3)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2, infertype' varGamma locGamma e3) of
                (SOME bool, SOME t2, SOME t3) => (if t2 = t3 then SOME t2 else NONE)  (* La condizione deve essere booleana, i rami devono avere lo stesso tipo *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.Deref l) = (
            case lookup (locGamma,l) of
                SOME intref => SOME int  (* La dereferenziazione di intref restituisce int *)
                | NONE => NONE  (* Locazione non definita *)
        )
        | infertype' varGamma locGamma (Syntax.Assign (l,e)) = (
            case (lookup (locGamma,l), infertype' varGamma locGamma e) of
                (SOME intref, SOME int) => SOME unit  (* L'assegnamento a intref richiede int, restituisce unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.Skip) = SOME unit
        | infertype' varGamma locGamma (Syntax.Seq (e1,e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME unit, SOME t2) => SOME t2  (* La prima espressione deve essere unit, la sequenza ha il tipo della seconda espressione *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.While (e1,e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME bool, SOME unit) => SOME unit  (* La condizione deve essere booleana, il corpo deve essere unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.Choice(e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME unit, SOME unit) => SOME unit  (* Entrambi i rami devono essere unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.Parallel(e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME unit, SOME unit) => SOME unit  (* Entrambi i processi devono essere unit, restituisce unit *)
                | _ => NONE  (* Errore di tipo *)
        )
        | infertype' varGamma locGamma (Syntax.Await(e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME bool, SOME unit) => SOME unit  (* La condizione deve essere booleana, il blocco protetto deve essere unit *)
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
                    SOME typesList => SOME (RecordType typesList)
                    | NONE => NONE
            end
        )
        | infertype' varGamma locGamma (Syntax.Proj (lab, e)) = (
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
        | infertype' varGamma locGamma (Syntax.Var x) = 
            lookup (varGamma, x) (* Cerca il tipo della variabile nell'ambiente delle variabili *)
        | infertype' varGamma locGamma (Syntax.Fn (x, t, e)) = (
            case infertype' ((x, t)::varGamma) locGamma e of
                SOME t' => SOME (Arrow (t, t'))  (* The function has type T -> T' *)
                | NONE => NONE
        )
        | infertype' varGamma locGamma (Syntax.App (e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME (Arrow (tArg, tRes)), SOME t2) => if subtype t2 tArg then SOME tRes else
                    (raise Fail ("Errore di tipo nella applicazione: atteso argomento di tipo " ^ (type_to_string tArg) ^
                                ", ma ottenuto " ^ (type_to_string t2)))
                | (SOME t1, SOME t2) =>
                    (raise Fail ("Errore di tipo in application: attesa una funzione ma ottenuto " ^ (type_to_string t1)))
                | _ => NONE
        )
        | infertype' varGamma locGamma (Syntax.AppCBN (e1, e2)) = (
            (* Call-by-name: si usa il tipo statico dell'argomento non valutato *)
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME (Arrow (tArg, tRes)), SOME t2) => if subtype t2 tArg then SOME tRes else
                    (raise Fail ("Errore di tipo nella aplicazione CBN: atteso argomento di tipo " ^ (type_to_string tArg) ^ ", ma ottenuto " ^ (type_to_string t2)))
                | (SOME t1, SOME t2) => (raise Fail ("Errore di tipo in application CBN: attesa una funzione ma ottenuto " ^ (type_to_string t1)))
                | _ => NONE
        )
        | infertype' varGamma locGamma (Syntax.Cast (t, e)) = (
            case infertype' varGamma locGamma e of
                SOME t' =>
                    (* downcast statico: richiede che il tipo target t sia un sottotipo del tipo statico t' (t <: t') *)
                    if subtype t t' then SOME t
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
end;
