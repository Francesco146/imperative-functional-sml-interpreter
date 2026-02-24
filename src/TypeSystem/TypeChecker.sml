structure TypeChecker = struct
    
    fun infertype' varGamma locGamma (Syntax.Integer n) = SOME Types.int
        | infertype' varGamma locGamma (Syntax.Boolean b) = SOME Types.bool
        | infertype' varGamma locGamma (Syntax.Op (e1,opr,e2)) = (
            case (infertype' varGamma locGamma e1, opr, infertype' varGamma locGamma e2) of
                (SOME Types.int, Syntax.Plus, SOME Types.int) => SOME Types.int  
                | (SOME Types.int, Syntax.Minus, SOME Types.int) => SOME Types.int
                | (SOME Types.int, Syntax.Times, SOME Types.int) => SOME Types.int
                | (SOME Types.int, Syntax.Div, SOME Types.int) => SOME Types.int
                | (SOME Types.int, Syntax.Mod, SOME Types.int) => SOME Types.int
                
                | (SOME Types.int, Syntax.LT, SOME Types.int) => SOME Types.bool
                | (SOME Types.int, Syntax.LTEQ, SOME Types.int) => SOME Types.bool
                | (SOME Types.int, Syntax.GT, SOME Types.int) => SOME Types.bool
                | (SOME Types.int, Syntax.GTEQ, SOME Types.int) => SOME Types.bool  
                
                | (SOME Types.int, Syntax.Eq, SOME Types.int) => SOME Types.bool
                | (SOME Types.int, Syntax.NEQ, SOME Types.int) => SOME Types.bool
                | (SOME Types.bool, Syntax.Eq, SOME Types.bool) => SOME Types.bool
                | (SOME Types.bool, Syntax.NEQ, SOME Types.bool) => SOME Types.bool
                | (SOME (Types.RecordType f1), Syntax.Eq, SOME (Types.RecordType f2)) => if f1 = f2 then SOME Types.bool else NONE
                | (SOME (Types.RecordType f1), Syntax.NEQ, SOME (Types.RecordType f2)) => if f1 = f2 then SOME Types.bool else NONE
                
                | (SOME Types.bool, Syntax.And, SOME Types.bool) => SOME Types.bool
                | (SOME Types.bool, Syntax.Or, SOME Types.bool) => SOME Types.bool
                | _ => NONE  
        )
        | infertype' varGamma locGamma (Syntax.Not e) = (
            case infertype' varGamma locGamma e of
                SOME Types.bool => SOME Types.bool
                | _ => NONE
        )
        | infertype' varGamma locGamma (Syntax.If (e1,e2,e3)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2, infertype' varGamma locGamma e3) of
                (SOME Types.bool, SOME t2, SOME t3) => (if t2 = t3 then SOME t2 else NONE)  
                | _ => NONE  
        )
        | infertype' varGamma locGamma (Syntax.Deref e) = (
            case e of
                Syntax.Loc l => (case Store.lookup (locGamma,l) of SOME (Types.Ref t) => SOME t | SOME _ => NONE | NONE => NONE)
                | _ => (case infertype' varGamma locGamma e of SOME (Types.Ref t) => SOME t | _ => NONE)
        )
        | infertype' varGamma locGamma (Syntax.Assign (e1,e2)) = (
            case e1 of
                Syntax.Loc l => (case (Store.lookup (locGamma,l), infertype' varGamma locGamma e2) of (SOME (Types.Ref t), SOME t2) => (if Subtyping.subtype t2 t then SOME Types.unit else NONE) | _ => NONE)
                | _ => (case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of (SOME (Types.Ref t), SOME t2) => (if Subtyping.subtype t2 t then SOME Types.unit else NONE) | _ => NONE)
        )
        | infertype' varGamma locGamma (Syntax.Skip) = SOME Types.unit
        | infertype' varGamma locGamma (Syntax.Seq (e1,e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME Types.unit, SOME t2) => SOME t2  
                | _ => NONE  
        )
        | infertype' varGamma locGamma (Syntax.While (e1,e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME Types.bool, SOME Types.unit) => SOME Types.unit  
                | _ => NONE  
        )
        | infertype' varGamma locGamma (Syntax.Choice(e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME Types.unit, SOME Types.unit) => SOME Types.unit  
                | _ => NONE  
        )
        | infertype' varGamma locGamma (Syntax.Parallel(e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME Types.unit, SOME Types.unit) => SOME Types.unit  
                | _ => NONE  
        )
        | infertype' varGamma locGamma (Syntax.Await(e1, e2)) = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME Types.bool, SOME Types.unit) => SOME Types.unit  
                | _ => NONE  
        )
        | infertype' varGamma locGamma (Syntax.Record fields) = (
            
            let
                fun check [] acc = SOME (rev acc)
                | check ((l,e)::rest) acc = (
                    case infertype' varGamma locGamma e of
                        SOME t =>
                            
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
            Store.lookup (varGamma, x) 
        | infertype' varGamma locGamma (Syntax.Fn (x, t, e)) = (
            case infertype' ((x, t)::varGamma) locGamma e of
                SOME t' => SOME (Types.Arrow (t, t'))  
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
            
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME (Types.Arrow (tArg, tRes)), SOME t2) => if Subtyping.subtype t2 tArg then SOME tRes else
                    (raise Fail ("Errore di tipo nella applicazione CBN: atteso argomento di tipo " ^ (PrintType.type_to_string tArg) ^ ", ma ottenuto " ^ (PrintType.type_to_string t2)))
                | (SOME t1, SOME t2) => (raise Fail ("Errore di tipo nella applicazione CBN: attesa una funzione ma ottenuto " ^ (PrintType.type_to_string t1)))
                | _ => NONE
        )
        | infertype' varGamma locGamma (Syntax.Ref e) = (
            case infertype' varGamma locGamma e of
                SOME t => SOME (Types.Ref t)
                | NONE => NONE
        )
        | infertype' varGamma locGamma (Syntax.Cast (t, e)) = (
            case infertype' varGamma locGamma e of
                SOME t' =>
                    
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
            
            case infertype' varGamma locGamma e1 of
                SOME t1 => if t = t1 then infertype' ((x, t)::varGamma) locGamma e2 else NONE
                | NONE => NONE
        )
        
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
        | infertype' varGamma locGamma (Syntax.Loc l) = (
            case Store.lookup (locGamma, l) of
                SOME t => SOME t
                | NONE => NONE
        )
    | infertype' varGamma locGamma (Syntax.Rec (f,b)) = infertype' varGamma locGamma (Syntax.Fix b)
    | infertype' varGamma locGamma (Syntax.RecV (f,b)) = infertype' varGamma locGamma (Syntax.FixV b)
end;
