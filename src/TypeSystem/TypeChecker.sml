(* Inferenza dei tipi *)

structure TypeChecker = struct
    (* Funzione di inferenza del tipo
     *
     * Scopo: Calcolare il tipo statico (se esiste) di un'espressione secondo
     * le regole del sistema di tipi del linguaggio. La funzione `infertype'`
     * prende due ambienti e un'espressione e restituisce `SOME t` se l'espressione
     * ha tipo `t`, altrimenti `NONE` per indicare errore di tipo.
     *
     * Input:
     *  - varGamma : ambiente delle variabili term-level (lista di coppie (x, T))
     *  - locGamma : ambiente delle locazioni (store typing) (lista di coppie (l, T))
     *  - expr     : l'espressione da tipare (costrutti definiti in Syntax)
     *
     * Output:
     *  - SOME t : tipo inferito correttamente
     *  - NONE   : l'espressione non è tipabile sotto gli ambienti dati
     *
     * Proprieta' e convenzioni:
     *  - Il controllo dei tipi per applicazioni tiene conto del sottotipo
     *    tramite `Subtyping.subtype` (coercizioni ammesse staticamente).
     *  - I cast statici sono controllati (Cast e Fix sono gestiti qui
     *    con le regole specifiche documentate inline).
     *  - Per record si costruisce un `Types.RecordType` con l'elenco dei tipi
     *    dei campi mantenendo l'ordine e verificando etichette uniche.
     *  - Le locazioni (`Loc l`) vengono risolte interrogando `locGamma` via
     *    `Store.lookup`, che restituisce il tipo associato alla locazione.
     *
     * Errori comuni gestiti:
     *  - Tipo della condizione non booleano in `If`/`While`.
     *  - Applicazione su valore non-funzione.
     *  - Assegnamento su non-loc o mismatch di tipi per l'assegnamento.
     *  - Cast statici non consentiti secondo le regole di sottotipo.
     *
     * Nota: Questa funzione 
     * - non muta gli ambienti, li usa solo per ricerca dei tipi;
     * - deve essere richiamata ricorsivamente su sottoespressioni per
     *   inferire i loro tipi; molte regole seguono la semantica CBV/CBN
     *   distinguendo costruzioni come `Let` e `LetCBN` dove necessario.
     *)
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
        (* =====================================================================
         * ESERCIZIO: Tipizzazione Deref (dereferenziamento)
         * =====================================================================
         * 
         * Regola di tipo:
         *   Γ ⊢ e : ref T
         *   ---------------
         *   Γ ⊢ !e : T
         * 
         * Suggerimenti:
         *   - Se e = Syntax.Loc l, cerca il tipo in locGamma con Store.lookup
         *   - Il tipo della locazione deve essere Types.Ref t
         *   - Restituisci il tipo contenuto t (non ref t)
         *   - Se e non è una locazione, inferisci il suo tipo e verifica
         *     che sia Types.Ref t
         *)
        | infertype' varGamma locGamma (Syntax.Deref e) = 
            raise Fail "TODO: Implementare tipizzazione Deref"
        (* =====================================================================
         * ESERCIZIO: Tipizzazione Assign (assegnamento)
         * =====================================================================
         * 
         * Regola di tipo:
         *   Γ ⊢ e1 : ref T   Γ ⊢ e2 : T'   T' <: T
         *   ------------------------------------------
         *   Γ ⊢ e1 := e2 : unit
         * 
         * Suggerimenti:
         *   - Se e1 = Syntax.Loc l, cerca il tipo in locGamma
         *   - Il tipo di e1 deve essere Types.Ref t
         *   - Il tipo di e2 deve essere sottotipo di t (usa Subtyping.subtype)
         *   - L'assegnamento restituisce sempre Types.unit
         *   - Se il sottotipo non è valido, restituisci NONE
         *)
        | infertype' varGamma locGamma (Syntax.Assign (e1,e2)) = 
            raise Fail "TODO: Implementare tipizzazione Assign"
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
        (* =====================================================================
         * ESERCIZIO: Tipizzazione Ref (allocazione)
         * =====================================================================
         * 
         * Regola di tipo:
         *   Γ ⊢ e : T
         *   -----------------
         *   Γ ⊢ ref e : ref T
         * 
         * Suggerimenti:
         *   - Inferisci il tipo di e
         *   - Se e ha tipo T, restituisci Types.Ref T
         *   - ref può contenere qualsiasi tipo (int, bool, record, funzione...)
         *)
        | infertype' varGamma locGamma (Syntax.Ref e) = 
            raise Fail "TODO: Implementare tipizzazione Ref"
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
        | infertype' varGamma locGamma (Syntax.Loc l) = (
            case Store.lookup (locGamma, l) of
                SOME t => SOME t
                | NONE => NONE
        )
    | infertype' varGamma locGamma (Syntax.Rec (f,b)) = infertype' varGamma locGamma (Syntax.Fix b)
    | infertype' varGamma locGamma (Syntax.RecV (f,b)) = infertype' varGamma locGamma (Syntax.FixV b)
end;
