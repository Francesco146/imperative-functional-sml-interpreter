(* Carica la libreria Random per supportare operazioni non-deterministiche *)
load "Random";
load "Int";
load "Bool";
load "Real";
val rng = Random.newgen();
(* Genera un numero casuale tra 0 e 1 *)
fun rand() = Random.random rng;

(* Le locazioni (variabili) sono rappresentate come stringhe *)
type loc = string

(* Tipi per il type checker *)
datatype type_L1 =
            int    (* Tipo intero *)
        | unit   (* Tipo unità (void) *)
        | bool   (* Tipo booleano *)
        | Arrow of type_L1 * type_L1  (* Tipo funzione T1 -> T2 *)
        | RecordType of (string * type_L1) list  (* Tipo record: lista ordinata di (etichetta, tipo) *)

(* Operazioni supportate nel linguaggio *)
datatype oper = Plus    (* Operazione di addizione *)
              | GTEQ    (* Confronto maggiore o uguale a *)

(* L'albero di sintassi astratta del linguaggio *)
datatype expr =
      Integer of int            (* Letterale intero (es. 5) *)
    | Boolean of bool           (* Letterale booleano (es. true) *)
    | Op of expr * oper * expr  (* Operazione binaria (es. x + y) *)
    | If of expr * expr * expr  (* Espressione condizionale (if e1 then e2 else e3) *)
    | Assign of loc * expr      (* Assegnamento (x := e) *)
    | Deref of loc              (* Dereferenziazione/accesso alla variabile (!x) *)
    | Skip                      (* Istruzione nulla *)
    | Seq of expr * expr        (* Composizione sequenziale (e1; e2) *)
    | While of expr * expr      (* Ciclo while (while e1 do e2) *)
    | Choice of expr * expr     (* Scelta non-deterministica (e1 ⊕ e2) *)
    | Parallel of expr * expr   (* Esecuzione parallela (e1 || e2) *)
    | Await of expr * expr      (* Esecuzione atomica con guardia (await e1 protect e2 end) *)
    | Record of (string * expr) list  (* Record: lista ordinata di (etichetta, espressione) *)
    | Proj of string * expr           (* Proiezione: #label e *)
    | Cast of type_L1 * expr          (* Downcast: (T) e *)
    | Var of string                   (* Variabile x *)
    | Fn of string * type_L1 * expr   (* fn x : T => e *)
    | App of expr * expr              (* Applicatione di funzione e1 e2 *)
    | AppCBN of expr * expr           (* Applicatione call-by-name: non valutiamo l'argomento, sostituiamo direttamente *)
    | Let of string * type_L1 * expr * expr (* let x : T = e1 in e2 *)
    | LetCBN of string * type_L1 * expr * expr (* let call-by-name: non valutare e1, sostituire direttamente *)
    ;

(* Determina se un'espressione è un valore (cioè completamente valutata) *)
fun is_value (Integer n) = true
    | is_value (Boolean b) = true
    | is_value (Skip) = true
    | is_value (Fn (x, t, e)) = true  (* Le funzioni sono valori *)
    | is_value (Record fields) = List.all (fn (_,e) => is_value e) fields
    | is_value _ = false

fun value_to_string (Integer n) = Int.toString n
    | value_to_string (Boolean b) = Bool.toString b
    | value_to_string Skip = "skip"
    | value_to_string (Fn _) = "<function>"
    | value_to_string (Record fields) =
                let
                        fun fld_to_str [] = ""
                            | fld_to_str ((l,v)::[]) = l ^ " = " ^ (value_to_string v)
                            | fld_to_str ((l,v)::rest) = l ^ " = " ^ (value_to_string v) ^ ", " ^ fld_to_str rest
                in
                        "{ " ^ fld_to_str fields ^ " }"
                end
    | value_to_string _ = "<value>"


(* Contatore per generare nomi freschi *)
val fresh_counter = ref 0
fun fresh_name base = (
        fresh_counter := !fresh_counter + 1;
        base ^ "_" ^ Int.toString(!fresh_counter)
)

fun list_mem [] _ = false
    | list_mem (h::t) x = (h = x) orelse list_mem t x

(* union semplice che preserva elementi senza duplicati *)
fun list_union l1 l2 =
        let
                fun aux [] acc = acc
                    | aux (x::xs) acc = if list_mem acc x then aux xs acc else aux xs (x::acc)
        in aux l1 l2 end

fun list_remove [] _ = []
    | list_remove (h::t) x = if h = x then list_remove t x else h :: list_remove t x

(* Calcola le variabili libere di un'espressione *)
fun free_vars (Integer _) = []
    | free_vars (Boolean _) = []
    | free_vars Skip = []
    | free_vars (Var x) = [x]
    | free_vars (Op (e1, _, e2)) = list_union (free_vars e1) (free_vars e2)
    | free_vars (If (e1,e2,e3)) = list_union (free_vars e1) (list_union (free_vars e2) (free_vars e3))
    | free_vars (Assign (_, e)) = free_vars e
    | free_vars (Deref _) = []
    | free_vars (Seq (e1, e2)) = list_union (free_vars e1) (free_vars e2)
    | free_vars (While (e1, e2)) = list_union (free_vars e1) (free_vars e2)
    | free_vars (Choice (e1, e2)) = list_union (free_vars e1) (free_vars e2)
    | free_vars (Parallel (e1, e2)) = list_union (free_vars e1) (free_vars e2)
    | free_vars (Await (e1, e2)) = list_union (free_vars e1) (free_vars e2)
    | free_vars (Record fields) = List.foldl (fn ((_,e), acc) => list_union (free_vars e) acc) [] fields
    | free_vars (Proj (_, e)) = free_vars e
    | free_vars (Cast (_, e)) = free_vars e
    | free_vars (Fn (x, _, e)) = list_remove (free_vars e) x
    | free_vars (App (e1, e2)) = list_union (free_vars e1) (free_vars e2)
    | free_vars (AppCBN (e1, e2)) = list_union (free_vars e1) (free_vars e2)
    | free_vars (Let (x, _, e1, e2)) = list_union (free_vars e1) (list_remove (free_vars e2) x)
    | free_vars (LetCBN (x, _, e1, e2)) = list_union (free_vars e1) (list_remove (free_vars e2) x)

(* Rinomina le occorrenze libere di "oldv" in "newv" evitando di entrare in scope che shadowano la variabile *)
fun rename_free _ _ (Integer n) = Integer n
    | rename_free _ _ (Boolean b) = Boolean b
    | rename_free _ _ Skip = Skip
    | rename_free old new (Var x) = if x = old then Var new else Var x
    | rename_free old new (Op (e1, opr, e2)) = Op (rename_free old new e1, opr, rename_free old new e2)
    | rename_free old new (If (e1,e2,e3)) = If (rename_free old new e1, rename_free old new e2, rename_free old new e3)
    | rename_free old new (Assign (l, e)) = Assign (l, rename_free old new e)
    | rename_free old new (Deref l) = Deref l
    | rename_free old new (Seq (e1, e2)) = Seq (rename_free old new e1, rename_free old new e2)
    | rename_free old new (While (e1, e2)) = While (rename_free old new e1, rename_free old new e2)
    | rename_free old new (Choice (e1, e2)) = Choice (rename_free old new e1, rename_free old new e2)
    | rename_free old new (Parallel (e1, e2)) = Parallel (rename_free old new e1, rename_free old new e2)
    | rename_free old new (Await (e1, e2)) = Await (rename_free old new e1, rename_free old new e2)
    | rename_free old new (Record fields) = Record (List.map (fn (l,e) => (l, rename_free old new e)) fields)
    | rename_free old new (Proj (lab, e)) = Proj (lab, rename_free old new e)
    | rename_free old new (Cast (t, e)) = Cast (t, rename_free old new e)
    | rename_free old new (Fn (x, t, e)) = if x = old then Fn (x, t, e) else Fn (x, t, rename_free old new e)
    | rename_free old new (App (e1, e2)) = App (rename_free old new e1, rename_free old new e2)
    | rename_free old new (AppCBN (e1, e2)) = AppCBN (rename_free old new e1, rename_free old new e2)
    | rename_free old new (Let (x, t, e1, e2)) = Let (x, t, rename_free old new e1, if x = old then e2 else rename_free old new e2)
    | rename_free old new (LetCBN (x, t, e1, e2)) = LetCBN (x, t, rename_free old new e1, if x = old then e2 else rename_free old new e2)

fun subst v x (Integer n) = Integer n (* Sostituzione di variabili: sostituisce x con v nell'espressione *)
    | subst v x (Boolean b) = Boolean b
    | subst v x (Skip) = Skip
    | subst v x (Var y) = if x = y then v else Var y (* Sostituisce solo se x corrisponde a y *)
    | subst v x (Op (e1, opr, e2)) = Op (subst v x e1, opr, subst v x e2) (* Sostituisce ricorsivamente in entrambi gli operandi *)
    | subst v x (If (e1, e2, e3)) = If (subst v x e1, subst v x e2, subst v x e3) (* Sostituisce ricorsivamente in condizione e rami *)
    | subst v x (Assign (l, e)) = Assign (l, subst v x e) (* Sostituisce solo nell'espressione assegnata *)
    | subst v x (Deref l) = Deref l
    | subst v x (Seq (e1, e2)) = Seq (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in entrambe le espressioni *)
    | subst v x (While (e1, e2)) = While (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in condizione e corpo *)
    | subst v x (Choice (e1, e2)) = Choice (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in entrambi i rami *)
    | subst v x (Parallel (e1, e2)) = Parallel (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in entrambi i processi *)
    | subst v x (Await (e1, e2)) = Await (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in condizione e blocco protetto *)
    | subst v x (App (e1, e2)) = App (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in funzione e argomento *)
    | subst v x (AppCBN (e1, e2)) = AppCBN (subst v x e1, subst v x e2) (* Sostituisce anche per CBN *)
    | subst v x (Fn (y, t, e)) =
        if x = y then Fn (y, t, e)   (* x è legato, nessuna sostituzione *)
        else (
            (* Se il binder y appare nelle variabili libere di v, facciamo alpha-conversion per evitare capture *)
            if list_mem (free_vars v) y then
                let
                    val z = fresh_name y
                    val e_ren = rename_free y z e
                in Fn (z, t, subst v x e_ren) end
            else Fn (y, t, subst v x e)
        )
    | subst v x (Let (y, t, e1, e2)) =
        if x = y then Let (y, t, subst v x e1, e2)  (* x è riassegnato in e2 *)
        else (
            if list_mem (free_vars v) y then
                let
                    val z = fresh_name y
                    val e2_ren = rename_free y z e2
                in Let (z, t, subst v x e1, subst v x e2_ren) end
            else Let (y, t, subst v x e1, subst v x e2)
        )
    | subst v x (LetCBN (y, t, e1, e2)) =
        if x = y then LetCBN (y, t, subst v x e1, e2)  (* x è riassegnato in e2 *)
        else (
            if list_mem (free_vars v) y then
                let
                    val z = fresh_name y
                    val e2_ren = rename_free y z e2
                in LetCBN (z, t, subst v x e1, subst v x e2_ren) end
            else LetCBN (y, t, subst v x e1, subst v x e2)
        )
    | subst v x (Record fields) = Record (List.map (fn (lab, e) => (lab, subst v x e)) fields)
    | subst v x (Proj (lab, e)) = Proj (lab, subst v x e)
    | subst v x (Cast (t, e)) = Cast (t, subst v x e)
    ;



(* Lo store rappresenta lo stato della memoria: una lista di coppie locazione-valore *)
type store = (loc * int) list


(* Helper per stampare un nome umano leggibile per un tipo_L1 *)
fun type_name int = "int"
    | type_name bool = "bool"
    | type_name unit = "unit"
    | type_name (Arrow (t1, t2)) = type_name t1 ^ " -> " ^ (type_name t2)
    | type_name (RecordType fields) =
        let
            fun fld_to_str [] = ""
              | fld_to_str ((l,t)::[]) = l ^ " : " ^ (type_name t)
              | fld_to_str ((l,t)::rest) = l ^ " : " ^ (type_name t) ^ ", " ^ fld_to_str rest
        in
            "{ " ^ fld_to_str fields ^ " }"
        end

(* Helper runtime: estrai il tipo dell'argomento da un valore runtime.
     Restituisce SOME t se il valore è un valore il cui "tipo dell'argomento"
     è t (Integer -> int, Boolean -> bool, Skip -> unit, Fn -> parametro annotato)
     altrimenti NONE. Questo permette controlli runtime semplici confrontando
     solo il tipo del parametro della funzione (come richiesto dal linguaggio).
*)
fun arg_type_of_value (Integer _) = SOME int
    | arg_type_of_value (Boolean _) = SOME bool
    | arg_type_of_value Skip = SOME unit
    | arg_type_of_value (Fn (_, t, _)) = SOME t
    | arg_type_of_value (Record fields) =
        (* Rappresenta il 'tipo' di un valore di record come RecordType con i tipi di argomento runtime annotati dei campi.
           Nota: viene utilizzato solo per verificare l'applicazione della funzione in cui i tipi di parametro sono semplici; 
           restituisce NONE se un campo ha un tipo di argomento sconosciuto. *)
        let
            fun gather [] acc = SOME (rev acc)
                            | gather ((l,v)::rest) acc = (
                                        case arg_type_of_value v of
                                                SOME t => gather rest ((l, t)::acc)
                                            | NONE => NONE)
        in
            (case gather fields [] of
                SOME ts => SOME (RecordType ts)
              | NONE => NONE)
        end
    | arg_type_of_value _ = NONE

(* Sottotipi: riflessivo, transitivo, con regole per record e funzioni *)
fun subtype t1 t2 =
        let
                (* helper: controlla la lista dei campi dei record ignorando l'ordine convertendoli in una ricerca simile ad una mappa *)
                fun find_type [] lab = NONE
                    | find_type ((l,t)::rest) lab = if l = lab then SOME t else find_type rest lab

                    (* Per la sottotipizzazione dei record seguiamo le regole width/depth/perm:
                        un tipo record R1 è sottotipo di R2 se R1 contiene almeno tutti i campi richiesti da R2
                        (regola di "width") e, per ogni campo richiesto, il tipo del campo in R1 è sottotipo del tipo
                        corrispondente in R2 (regola di "depth"). L'ordine delle etichette non è rilevante perché
                        confrontiamo i campi per etichetta (permutazione). In pratica: un record "più ricco"
                        (con più campi) è considerato sottotipo di uno "più povero" se soddisfa i campi richiesti.
                    *)
                        fun record_depth_width_covariant fields1 fields2 =
                                let
                                        fun check [] = true
                                            | check ((l,t2)::rest) = (
                                                        case find_type fields1 l of
                                                                SOME t1 => (subtype t1 t2) andalso check rest
                                                            | NONE => false)
                                in check fields2 end

                        fun rec_sub f1 f2 = record_depth_width_covariant f1 f2

                (* uguaglianza strutturale per i tipi, tranne che utilizziamo il sottotipo in modo ricorsivo *)
                fun aux (int, int) = true
                    | aux (bool, bool) = true
                    | aux (unit, unit) = true
                    | aux (Arrow(t1a, t1r), Arrow(t2a, t2r)) = (subtype t2a t1a) andalso (subtype t1r t2r)
                    | aux (RecordType f1, RecordType f2) = rec_sub f1 f2
                    | aux (_, _) = false
        in
                if t1 = t2 then true
                else aux (t1, t2)
        end

(* Converte un valore runtime in un tipo statico di target, restituendo un valore (eventualmente tagliato).
    Logica simile alla riduzione/valutazione di cast, ma opera esclusivamente su espressioni di valore.
    Genera un errore in caso di valori incompatibili.
*)
fun value_cast_to_type (t, v) =
    (case (t, v) of
        (RecordType targetFields, Record srcFields) => (
            let
                fun find_field [] lab = NONE
                    | find_field ((l,v)::rest) lab = if l = lab then SOME v else find_field rest lab
                fun build [] acc = Record (rev acc)
                    | build ((lab, treq)::rest) acc = (
                        case find_field srcFields lab of
                            SOME fv => (
                                case arg_type_of_value fv of
                                    SOME tv => 
                                        if subtype tv treq then 
                                            build rest ((lab, fv)::acc)
                                        else 
                                            raise Fail (
                                                "Runtime: downcast fallito per campo '" ^ lab ^ "': atteso tipo " ^ (type_name treq) ^ ", ma ottenuto " ^ (type_name tv) ^ ". Valore sorgente del campo: " ^ value_to_string fv ^ "."
                                            )
                                    | NONE => raise Fail (
                                        "Runtime: downcast fallito per campo '" ^ lab ^ "': tipo del campo sorgente non riconosciuto. Valore sorgente del campo: " ^ value_to_string fv ^ "."
                                    )
                            )
                            | NONE => (
                                let 
                                    val srcTypeStr = (case arg_type_of_value (Record srcFields) of SOME st => type_name st | NONE => "sconosciuto")
                                in 
                                    raise Fail (
                                        "Runtime: downcast fallito: il valore runtime non contiene il campo '" ^ lab ^ "' richiesto dal tipo target " ^ (type_name t) ^ " (valore sorgente: " ^ srcTypeStr ^ ")"
                                    )
                                end
                            )
                        )
            in build targetFields [] end
        )
        | (Arrow (argT, resT), Fn (_, srcParamT, _)) => (
            if subtype argT srcParamT then v
            else 
                raise Fail (
                    "Runtime: downcast fallito a tipo " ^ (type_name t) ^ ": parametro incompatibile. Il valore sorgente è una funzione con parametro " ^ (type_name srcParamT) ^ ", ma il contesto richiede una funzione che accetti " ^ (type_name argT) ^ "."
                )
            )
        | (_, _) => (
            case arg_type_of_value v of
                NONE => raise Fail ("Runtime: downcast fallito: argomento non riconosciuto")
                | SOME tv => 
                    if tv = t then v 
                    else raise Fail (
                        "Runtime: downcast fallito a tipo " ^ (type_name t) ^ " da tipo " ^ (type_name tv) ^ "."
                    )
        )
    )


(* Controllo runtime se un valore runtime 'v' è di tipo 't' (utilizzato per i downcast dinamici) *)
fun value_has_type v t =
    (case (v, t) of
         (Fn (_, paramT, _), Arrow (argT, _)) =>
                (* Controllo per valori funzione a runtime: per la controvarianza degli argomenti,
                    una funzione il cui parametro ha tipo "paramT" può essere usata dove si richiede
                    Arrow(argT, _) se vale argT <: paramT. In altre parole, per poter usare una funzione
                    con parametro "paramT" in un contesto che richiede "argT", serve che argT sia
                    sottotipo di paramT (gli argomenti sono invertiti nella relazione). *)
    subtype argT paramT
       | (Record fieldsV, RecordType fieldsT) => (
            let
                fun find [] lab = NONE
                  | find ((l,t)::rest) lab = if l = lab then SOME t else find rest lab
                fun check [] = true
                  | check ((l,t)::rest) = (
                        case find fieldsV l of
                            SOME v => (
                                case arg_type_of_value v of
                                    SOME tv => (subtype tv t) andalso check rest
                                  | NONE => false)
                          | NONE => false)
            in check fieldsT end)
       | _ => (
            case arg_type_of_value v of
                NONE => false
              | SOME tv => (tv = t)
         )
    )

(* Helper che centralizza il controllo del tipo dell'argomento e l'applicazione (beta-reduction).
     Riceve: la funzione Fn(x,t,body), l'argomento valore v e lo store s.
     Se i tipi combaciano ritorna SOME(subst v x body, s), altrimenti solleva Fail con messaggio chiaro.
*)
fun check_and_apply_fn_value (f, v, s) =
    (case f of
        Fn (x, t, body) => (
            case arg_type_of_value v of
                SOME tArg => (
                    if subtype tArg t then (
                        (* Casta e adatta il valore di runtime al tipo di parametro in modo che la sostituzione rispetti la forma prevista del record. *)
                        let val v' = value_cast_to_type (t, v) in SOME (subst v' x body, s) end
                    ) else
                        raise Fail ("Errore di tipo in applicazione: atteso argomento di tipo " ^ (type_name t) ^ ", ma ottenuto " ^ (type_name tArg))
                )
              | NONE => raise Fail ("Errore di tipo in applicazione: argomento non riconosciuto")
        )
      | _ => raise Fail "Applicazione non su funzione"
    )



(* Cerca una locazione nello store, restituendo NONE se non trovata *)
fun lookup ( [], l ) = NONE
    | lookup ( (l',n')::pairs, l) =
     (* Se l è la loc cercata ret il val, altrimenti procedo ricorsivamente *)
        if l = l' then
            SOME n'
        else
            lookup (pairs,l)

(* Funzione ausiliaria per update: costruisce un nuovo store accumulando gli elementi front *)
fun update' front [] (l,n) = NONE
    | update' front ((l',n')::pairs) (l,n) =
        if l = l' then
            SOME(front @ ((l,n)::pairs) )  (* Trovata la locazione, aggiorna il suo valore appendendo il nuovo valore *)
        else
            update' ((l',n')::front) pairs (l,n)  (* Continua la ricerca *)

(* Aggiorna una locazione nello store con un nuovo valore *)
fun update (s, (l,n)) = update' [] s (l,n)

(* Semantica Operazionale Small Step *)
(* (exp, mem) -> (exp', mem') *)
fun reduce (Integer n,s) = NONE  (* Gli int non si riducono *)
    | reduce (Boolean b,s) = NONE  (* I bool non si riducono *)
    | reduce (Op (e1,opr,e2),s) =
        (
            case (e1,opr,e2) of
              (Integer n1, Plus, Integer n2) => SOME(Integer (n1+n2), s)    (* Calcola addizione *)
            | (Integer n1, GTEQ, Integer n2) => SOME(Boolean (n1 >= n2), s) (* Calcola confronto *)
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
    | reduce (If (e1,e2,e3),s) =
        (
            case e1 of
              Boolean(true) => SOME(e2,s)   (* Se la condizione è vera, scegli il ramo 'then' *)
            | Boolean(false) => SOME(e3,s)  (* Se la condizione è falsa, scegli il ramo 'else' *)
            | _ => (
                case reduce (e1,s) of
                      SOME(e1',s') => SOME(If(e1',e2,e3),s')  (* Riduci la condizione per prima *)
                    | NONE => NONE
            )
        )
    | reduce (Deref l,s) =
        (
                        case lookup (s,l) of
                            SOME n => SOME(Integer n,s) (* Ottieni il valore alla locazione l *)
                        | NONE => raise Fail ("Locazione non definita: " ^ l)
        )
    | reduce (Assign (l,e),s) =
        (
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
    | reduce (While (e1,e2),s) = SOME( If(e1,Seq(e2,While(e1,e2)),Skip),s) (* Riscrive while come if-then-else *)
    (* NOTA: La riduzione di While usa la regola standard di riscrittura:
       while e1 do e2 ≡ if e1 then (e2; while e1 do e2) else skip *)
    | reduce (Skip,s) = NONE  (* Skip non si riduce *)
    | reduce (Seq (e1,e2),s) =
        (
            case e1 of
                Skip => SOME(e2,s)  (* Prima espressione completata, passa alla seconda *)
                | _ => (
                    case reduce (e1,s) of
                        SOME (e1',s') => SOME(Seq (e1',e2), s') (* Riduci la prima espressione *)
                        | NONE => NONE
                )
        )
    | reduce (Choice(e1, e2), s) =
        (  (* Scelta single thread, solo un ramo viene eseguito se entrambi possono fare uno step *)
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
    | reduce (Parallel(e1, e2), s) =
        (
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
    | reduce (Cast (t, e), s) =
        (
            if is_value e then (
                (* controllo dinamico e taglio dei campi extra per i target record *)
                case (t, e) of
                    (RecordType targetFields, Record srcFields) => (
                            let
                                fun find_field [] lab = NONE
                                    | find_field ((l,v)::rest) lab = if l = lab then SOME v else find_field rest lab
                                (* build restituisce SOME(record) se tutto ok, altrimenti solleva Fail*)
                                fun build [] acc = SOME (Record (rev acc))
                                    | build ((lab, treq)::rest) acc = (
                                        case find_field srcFields lab of
                                            SOME v => (case arg_type_of_value v of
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
    | reduce (App (e1, e2), s) =
        (case e1 of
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
    | reduce (AppCBN (e1, e2), s) =
        (case e1 of
            Fn (x, t, body) =>
                (* CBN: non valutiamo e2, sostituiamo direttamente l'espressione nel corpo *)
                SOME (subst e2 x body, s)
          | _ => (
                case reduce (e1, s) of
                    SOME (e1', s') => SOME (AppCBN (e1', e2), s')
                  | NONE => NONE
            )
        )
    | reduce (Record fields, s) =
        (
            (* Valuta i campi da sinistra a destra. Se un campo non è un valore, riducilo. *)
            let
                fun reduce_fields [] = NONE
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
                        (* We try to evaluate leftmost non-value field by delegating to reduce_fields. *)
                        let
                            fun aux acc [] = NONE
                              | aux acc ((lab,e)::rest) =
                                    if is_value e then aux (acc @ [(lab,e)]) rest
                                    else (
                                        case reduce (e,s) of
                                            SOME (e', s') => SOME (Record (acc @ [(lab,e')] @ rest), s')
                                          | NONE => NONE
                                    )
                        in aux [] fields
                        end
                    )
            end
        )
    | reduce (Proj (lab, e), s) =
        (
            case e of
                Record fields => (
                    (* Trova l'etichetta nei campi (le etichette sono ordinate ma accettiamo la ricerca per nome) *)
                    let
                        fun find [] = NONE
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
    ;

(* Valuta un'espressione a un valore applicando ripetutamente reduce *)
(* Semantica Operazionale Small Step *)
fun evaluate (e,s) = case reduce (e,s) of
      NONE => (e,s)  (* Nessuna ulteriore riduzione possibile *)
    | SOME (e',s') => evaluate (e',s')  (* Continua la riduzione *)

(* Tipi delle locazioni *)
datatype type_loc =
      intref  (* Riferimento a un intero *)

(* Ambiente dei tipi: mappa le locazioni ai loro tipi *)
type typeEnv = (loc * type_loc) list

(* Aggiungi gli ambienti delle variabili per supportare le variabili delle funzioni *)
(* Per prima cosa, aggiungi un nuovo tipo per gli ambienti delle variabili *)
type varEnv = (string * type_L1) list


(* Helper: converti un type_L1 in una stringa leggibile *)
fun type_to_string int = "int"
    | type_to_string bool = "bool"
    | type_to_string unit = "unit"
    | type_to_string (Arrow (t1, t2)) = (type_to_string t1) ^ " -> " ^ (type_to_string t2)
    | type_to_string (RecordType fields) =
        let
            fun fld_str [] = ""
              | fld_str ((l,t)::[]) = l ^ " : " ^ (type_to_string t)
              | fld_str ((l,t)::rest) = l ^ " : " ^ (type_to_string t) ^ ", " ^ fld_str rest
        in
            "{ " ^ fld_str fields ^ " }"
        end


(* Funzione di inferenza del tipo *)
fun infertype' varGamma locGamma (Integer n) = SOME int
    | infertype' varGamma locGamma (Boolean b) = SOME bool
    | infertype' varGamma locGamma (Op (e1,opr,e2))
        = (
            case (infertype' varGamma locGamma e1, opr, infertype' varGamma locGamma e2) of
                (SOME int, Plus, SOME int) => SOME int  (* L'addizione richiede interi, restituisce intero *)
                | (SOME int, GTEQ, SOME int) => SOME bool  (* Il confronto richiede interi, restituisce booleano *)
                | _ => NONE  (* Errore di tipo *)
        )
    | infertype' varGamma locGamma (If (e1,e2,e3))
        = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2, infertype' varGamma locGamma e3) of
                (SOME bool, SOME t2, SOME t3) => (if t2 = t3 then SOME t2 else NONE)  (* La condizione deve essere booleana, i rami devono avere lo stesso tipo *)
                | _ => NONE  (* Errore di tipo *)
        )
    | infertype' varGamma locGamma (Deref l)
        = (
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
    | infertype' varGamma locGamma (Seq (e1,e2))
        = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME unit, SOME t2) => SOME t2  (* La prima espressione deve essere unit, la sequenza ha il tipo della seconda espressione *)
                | _ => NONE  (* Errore di tipo *)
        )
    | infertype' varGamma locGamma (While (e1,e2))
        = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME bool, SOME unit) => SOME unit  (* La condizione deve essere booleana, il corpo deve essere unit *)
                | _ => NONE  (* Errore di tipo *)
        )
    | infertype' varGamma locGamma (Choice(e1, e2))
        = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME unit, SOME unit) => SOME unit  (* Entrambi i rami devono essere unit *)
                | _ => NONE  (* Errore di tipo *)
        )
    | infertype' varGamma locGamma (Parallel(e1, e2))
        = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME unit, SOME unit) => SOME unit  (* Entrambi i processi devono essere unit, restituisce unit *)
                | _ => NONE  (* Errore di tipo *)
        )
    | infertype' varGamma locGamma (Await(e1, e2))
        = (
            case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
                (SOME bool, SOME unit) => SOME unit  (* La condizione deve essere booleana, il blocco protetto deve essere unit *)
                | _ => NONE  (* Errore di tipo *)
        )
    | infertype' varGamma locGamma (Record fields) =
        (
            (* Controlla ogni tipo di espressione del campo in ordine e raccoglie i tipi in una lista. Assicura che le etichette siano uniche all'interno di questo record. *)
            let
                fun check [] acc = SOME (rev acc)
                  | check ((l,e)::rest) acc =
                        (case infertype' varGamma locGamma e of
                            SOME t =>
                                (* ensure label not already present in acc or rest *)
                                let
                                    fun existsLabel [] = false
                                      | existsLabel ((l',_)::xs) = (l = l') orelse existsLabel xs
                                in
                                    if existsLabel acc orelse existsLabel rest then NONE
                                    else check rest ((l,t)::acc)
                                end
                          | NONE => NONE)
            in
                case check fields [] of
                    SOME typesList => SOME (RecordType typesList)
                  | NONE => NONE
            end
        )
    | infertype' varGamma locGamma (Proj (lab, e)) =
        (
            case infertype' varGamma locGamma e of
                SOME (RecordType fields) => (
                    (* Field order matters for type equality; we must find the label at the exact position expected by its RecordType. *)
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
    | infertype' varGamma locGamma (Fn (x, t, e)) =
        (case infertype' ((x, t)::varGamma) locGamma e of
            SOME t' => SOME (Arrow (t, t'))  (* The function has type T -> T' *)
            | NONE => NONE)
    | infertype' varGamma locGamma (App (e1, e2)) =
        (case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
            (SOME (Arrow (tArg, tRes)), SOME t2) => if subtype t2 tArg then SOME tRes else
                (raise Fail ("Errore di tipo nella applicazione: atteso argomento di tipo " ^ (type_to_string tArg) ^
                             ", ma ottenuto " ^ (type_to_string t2)))
            | (SOME t1, SOME t2) =>
                (raise Fail ("Errore di tipo in application: attesa una funzione ma ottenuto " ^ (type_to_string t1)))
            | _ => NONE)
    | infertype' varGamma locGamma (AppCBN (e1, e2)) =
        (* Call-by-name: si usa il tipo statico dell'argomento non valutato *)
        (case (infertype' varGamma locGamma e1, infertype' varGamma locGamma e2) of
            (SOME (Arrow (tArg, tRes)), SOME t2) => if subtype t2 tArg then SOME tRes else
                (raise Fail ("Errore di tipo nella applicazione CBN: atteso argomento di tipo " ^ (type_to_string tArg) ^ ", ma ottenuto " ^ (type_to_string t2)))
            | (SOME t1, SOME t2) => (raise Fail ("Errore di tipo in application CBN: attesa una funzione ma ottenuto " ^ (type_to_string t1)))
            | _ => NONE)
    | infertype' varGamma locGamma (Cast (t, e)) =
        (case infertype' varGamma locGamma e of
            SOME t' =>
                (* downcast statico: richiede che il tipo target t sia un sottotipo del tipo statico t' (t <: t') *)
                if subtype t t' then SOME t
                else NONE
          | NONE => NONE)
    | infertype' varGamma locGamma (Let (x, t, e1, e2)) =
        (case infertype' varGamma locGamma e1 of
            SOME t1 => 
                if t = t1 then
                    infertype' ((x, t)::varGamma) locGamma e2
                else
                    NONE
            | NONE => NONE)
    | infertype' varGamma locGamma (LetCBN (x, t, e1, e2)) =
        (* LetCBN: accettiamo il tipo statico dell'espressione legata e proseguiamo *)
        (case infertype' varGamma locGamma e1 of
            SOME t1 => if t = t1 then infertype' ((x, t)::varGamma) locGamma e2 else NONE
            | NONE => NONE)
    ;

(* Carica librerie per ordinamento e conversione di stringhe *)
load "Listsort";
load "Int";
load "Bool";

(* Funzioni di pretty-printing *)
fun printop Plus = "+"
|   printop GTEQ = ">=";

(* Converte espressioni in stringhe per la stampa *)
fun printexp(Integer n) = Int.toString n
|   printexp(Boolean b) = Bool.toString b
|   printexp(Op(e1, opr, e2)) = "(" ^ (printexp e1) ^ (printop opr) ^ (printexp e2) ^ ")"
|   printexp(If(e1, e2, e3)) = "if " ^ (printexp e1) ^ " then " ^ (printexp e2) ^ " else " ^ (printexp e3)
|   printexp(Deref l) = "!" ^ l
|   printexp(Assign(l, e)) = l ^ ":=" ^ (printexp e)
|   printexp(Skip) = "skip"
|   printexp(Seq(e1, e2)) = (printexp(e1) ^ "; " ^ (printexp e2))
|   printexp(While(e1, e2)) = "while " ^ (printexp e1) ^ " do " ^ (printexp e2)
|   printexp(Choice(e1, e2)) = (printexp e1) ^ " ⊕ " ^ (printexp e2)
|   printexp(Parallel(e1, e2)) = (printexp e1) ^ " || " ^ (printexp e2)
|   printexp(Await(e1, e2)) = "await " ^ (printexp e1) ^ " protect " ^ (printexp e2) ^ " end"
|   printexp(Record fields) =
        let
            fun fld_print [] = ""
              | fld_print ((l,e)::[]) = l ^ " = " ^ (printexp e)
              | fld_print ((l,e)::rest) = l ^ " = " ^ (printexp e) ^ ", " ^ fld_print rest
        in
            "{ " ^ fld_print fields ^ " }"
        end
|   printexp(Var x) = x
|   printexp(Fn(x, t, e)) = "(fn " ^ x ^ " : " ^ (printtype t) ^ " => " ^ (printexp e) ^ ")"
|   printexp(App(e1, e2)) = "(" ^ (printexp e1) ^ " " ^ (printexp e2) ^ ")"
|   printexp(AppCBN(e1, e2)) = "(CBN " ^ (printexp e1) ^ " " ^ (printexp e2) ^ ")"
|   printexp(Let(x, t, e1, e2)) = "let " ^ x ^ " : " ^ (printtype t) ^ " = " ^ (printexp e1) ^ " in " ^ (printexp e2)
|   printexp(LetCBN(x, t, e1, e2)) = "letCBN " ^ x ^ " : " ^ (printtype t) ^ " = " ^ (printexp e1) ^ " in " ^ (printexp e2)
|   printexp(Proj(l, e)) = "#" ^ l ^ " " ^ (printexp e)
|   printexp(Cast(t, e)) = "(" ^ (printtype t) ^ ")" ^ (printexp e)

and printtype int = "int"
    | printtype bool = "bool"
    | printtype unit = "unit"
    | printtype (Arrow (t1, t2)) = (printtype t1) ^ " -> " ^ (printtype t2)
    | printtype (RecordType fields) =
        let
            fun fld_print [] = ""
              | fld_print ((l,t)::[]) = l ^ " : " ^ (printtype t)
              | fld_print ((l,t)::rest) = l ^ " : " ^ (printtype t) ^ ", " ^ fld_print rest
        in
            "{ " ^ fld_print fields ^ " }"
        end
;

(* Funzione ausiliaria per stampare il contenuto dello store *)
fun printstore' [] = ""
|   printstore' ((l,n)::pairs) = l ^ "=" ^ (Int.toString n) ^ " " ^ (printstore' pairs)

(* Stampa lo store, ordinando le locazioni alfabeticamente *)
fun printstore pairs =
	let val pairs' = Listsort.sort(fn ((l,n), (l', n')) => String.compare(l, l')) pairs
	in "{" ^ printstore' pairs' ^ "}"
	end;

(* Stampa configurazione (espressione e store) *)
fun printconf(e,s) = "< " ^ (printexp e) ^ " , " ^ (printstore s) ^ ">";

(* Stampa ricorsivamente i passi di riduzione *)
fun printreduce'(e,s) =
    ( (case reduce(e,s) of
        SOME(e', s') => (TextIO.print("\n --> " ^ printconf(e', s')); printreduce'(e', s'))
        | NONE => (TextIO.print "\n -/-> ";
            if is_value e then TextIO.print "(un valore)\n"
            else TextIO.print "(bloccato - non è un valore)") )
        handle Fail msg => (TextIO.print("\n Errore: " ^ msg ^ "\n"))
    );

(* Stampa tutti i passi di riduzione di un'espressione *)
fun printreduce(e,s) = (
    TextIO.print("     " ^ (printconf(e,s)));
    printreduce'(e,s)
);

(* Programmi di esempio *)

(* Esempio 1: Semplice assegnamento e dereferenziazione *)
val p1 = Seq(Assign("l1", Integer 3), Deref("l1")); (* l1 := 3; !l1 *)
val s1 = [("l1", 1)];  (* Store iniziale: l1 = 1 *)
val gamma1 = [("l1", intref)];  (* Ambiente dei tipi: l1 è un riferimento a intero *)

(* Esempio 2: Loop che aggiunge 2 a l2 per ogni valore in l1 *)
val p2 = Seq(Assign("l1", Integer 3),
            Seq(Assign("l2", Integer 0),
                While(Op(Deref("l1"), GTEQ, Integer 1),
                    Seq(Assign("l2", Op(Deref("l2"), Plus, Integer 2)),
                        Assign("l1", Op(Deref("l1"), Plus, Integer ~1))))));
(* Questo programma è equivalente a:
    l1 := 3;
    l2 := 0;
    while !l1 >= 1 do
        l2 := !l2 + 2;
        l1 := !l1 - 1
   Alla fine, l2 conterrà 6 (2*3) *)
val s2 = [("l1", 0), ("l2", 0)];  (* Store iniziale: l1 = 0, l2 = 0 *)
val gamma2 = [("l1", intref), ("l2", intref)];  (* Ambiente dei tipi: l1 e l2 sono riferimenti a intero *)

(* Esempio 3: Scelta non-deterministica tra due assegnamenti *)
val p3 = Choice(Assign("l1", Integer 3), Assign("l1", Integer 5));
(* Questo programma assegnerà a l1 o il valore 3 o il valore 5, in modo non-deterministico *)
val s3 = [("l1", 0)];  (* Store iniziale: l1 = 0 *)
val gamma3 = [("l1", intref)];  (* Ambiente dei tipi: l1 è un riferimento a intero *)

(* Esempio 4: Esecuzione parallela di due incrementi *)
val p4 = Parallel(Assign("l1", Op(Deref("l1"), Plus, Integer 1)), Assign("l1", Op(Deref("l1"), Plus, Integer 1)));
(*  Questo programma incrementa l1 di 1 in due processi paralleli. A causa dell'interleaving,
    il valore finale di l1 potrebbe essere 9 (se i due processi eseguono entrambi la lettura di
    l1 quando vale ancora 8) o 10 (se eseguono in sequenza). Questo illustra una potenziale race condition. *)
val s4 = [("l1", 8)]  (* Store iniziale: l1 = 8 *)
val gamma4 = [("l1", intref)]  (* Ambiente dei tipi: l1 è un riferimento a intero *)

(* Esempio 5: Esecuzione parallela con await atomico *)
val p5 = Parallel(Assign("l", Integer 1), Await(Op(Deref("l"), GTEQ, Integer 1), Assign("l", Integer ~2)));
(*  Questo programma ha un processo che imposta l a 1 e un altro che aspetta che l sia >= 1
    prima di impostarlo a -2. L'await garantisce che la condizione e l'assegnamento vengano
    eseguiti atomicamente, evitando race condition. *)
val s5 = [("l", 0)]  (* Store iniziale: l = 0 *)
val gamma5 = [("l", intref)]  (* Ambiente dei tipi: l è un riferimento a intero *)

(*
mutex := 1;
x := 0;
await mutex >= 1 protect
    x := x + 1;
    mutex := 0
end
||
mutex := 1;
x := 0;
await mutex >= 1 protect
    x := x + 2;
    mutex := 0
end 
*)
val mutexExample =
    let
        val initMutex = Assign("mutex", Integer 1)  (* 1 = libero, 0 = occupato *)
        val acquireMutex = Await(Op(Deref("mutex"), GTEQ, Integer 1), Assign("mutex", Integer 0))
        val releaseMutex = Assign("mutex", Integer 1)
        val criticalSection1 =  Seq(acquireMutex,
                                Seq(Assign("x", Op(Deref("x"), Plus, Integer 1)), releaseMutex))
        val criticalSection2 =  Seq(acquireMutex,
                                Seq(Assign("x", Op(Deref("x"), Plus, Integer 2)), releaseMutex))
    in
        Seq(initMutex, Parallel(criticalSection1, criticalSection2))
    end
val mutexStore = [("mutex", 0), ("x", 0)]
val mutexGamma = [("mutex", intref), ("x", intref)]


(* EXTRA: BIG STEP SEMANTICS *)
(* La semantica big step operazionale valuta l'espressione in un solo passo, restituendo il risultato finale *)
(* (exp, mem) => (val, mem') *)
(* Semantica Operazionale Big Step *)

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
                        fun try_await (0, state) = (TextIO.print "Await timeout: raggiunto limite massimo di tentativi\n"; (Skip, state))
                          | try_await (n, state) =
                                let
                                    val (v, state') = eval_cond (cond, state)
                                in
                                    case v of
                                        Boolean true => evaluator (body, state')
                                      | Boolean false => try_await (n-1, state')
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
            Integer n => (Integer n, s)
            | Boolean b => (Boolean b, s)
            | Skip => (Skip, s)
            | Op (e1, opr, e2) =>
                let
                    val (v1, s1) = eval' (e1, s)
                    val (v2, s2) = eval' (e2, s1)
                in
                    case (v1, opr, v2) of
                        (Integer n1, Plus, Integer n2) => (Integer (n1 + n2), s2)
                        | (Integer n1, GTEQ, Integer n2) => (Boolean (n1 >= n2), s2)
                        | _ => raise Fail "Tipo incompatibile nelle operazioni"
                end
            | If (e1, e2, e3) =>
                let
                    val (v1, s1) = eval' (e1, s)
                in
                    case v1 of
                        Boolean true => eval' (e2, s1)
                        | Boolean false => eval' (e3, s1)
                        | _ => raise Fail "La condizione dell'if deve essere booleana"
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
                        | _ => raise Fail "La condizione del while deve essere booleana"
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
                            in
                                (case check_and_apply_fn_value (Fn (x, t, body), v2, s2) of
                                    SOME (e', s') => eval' (e', s')
                                  | NONE => raise Fail "Errore interno nella applicazione"
                                )
                            end
                        | _ => raise Fail "Applicazione non su funzione"
                end
            | AppCBN (e1, e2) =>
                let
                    val (v1, s1) = eval' (e1, s)
                in
                    case v1 of
                        Fn (x, t, body) => eval' (subst e2 x body, s1)
                      | _ => raise Fail "Applicazione CBN non su funzione (big-step CBV evaluator)"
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
                in
                    (case v of
                        Record fields => (
                            let
                                fun find [] = raise Fail ("Label non trovata nella proiezione big-step: " ^ lab)
                                  | find ((l,v)::rest) = if l = lab then v else find rest
                            in (find fields, s') end
                        )
                      | _ => raise Fail "Proiezione su espressione non-record"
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
                in
                    (case (t, v) of
                        (RecordType targetFields, Record srcFields) =>
                            let
                                fun find_field [] lab = NONE
                                  | find_field ((l,v)::rest) lab = if l = lab then SOME v else find_field rest lab

                                fun build [] acc = (Record (rev acc), s1)
                                  | build ((lab, treq)::rest) acc = (
                                        case find_field srcFields lab of
                                            SOME fv => (
                                                case arg_type_of_value fv of
                                                    SOME tv => if subtype tv treq then build rest ((lab, fv)::acc)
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
    in
        eval'
end;

(* Valutatore big-step call-by-name (non valuta gli argomenti, sostituisce le espressioni) *)
val eval_cbn =
        let
                fun eval'_cbn (exp, s) =
                        case exp of
                                Integer n => (Integer n, s)
                            | Boolean b => (Boolean b, s)
                            | Skip => (Skip, s)
                            | Op (e1, opr, e2) =>
                                        let
                                                val (v1, s1) = eval'_cbn (e1, s)
                                                val (v2, s2) = eval'_cbn (e2, s1)
                                        in
                                                case (v1, opr, v2) of
                                                        (Integer n1, Plus, Integer n2) => (Integer (n1 + n2), s2)
                                                    | (Integer n1, GTEQ, Integer n2) => (Boolean (n1 >= n2), s2)
                                                    | _ => raise Fail "Tipo incompatibile nelle operazioni"
                                        end
                            | If (e1, e2, e3) =>
                                        let val (v1, s1) = eval'_cbn (e1, s)
                                        in case v1 of
                                                Boolean true => eval'_cbn (e2, s1)
                                            | Boolean false => eval'_cbn (e3, s1)
                                            | _ => raise Fail "La condizione dell'if deve essere booleana"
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
                                                Fn (x, t, body) =>
                                                        (* In CBN non valutiamo e2: sostituiamo l'espressione e poi valutiamo il corpo *)
                                                        eval'_cbn (subst e2 x body, s1)
                                            | _ => raise Fail "Applicazione non su funzione"
                                        end
                            | AppCBN (e1, e2) =>
                                        let val (v1, s1) = eval'_cbn (e1, s)
                                        in case v1 of
                                                Fn (x, t, body) => eval'_cbn (subst e2 x body, s1)
                                            | _ => raise Fail "Applicazione CBN non su funzione"
                                        end
                            | Record fields => let fun eval_fields [] st acc = (Record (rev acc), st)
                                                                        | eval_fields ((l,e)::rest) st acc = let val (v, st') = eval'_cbn (e, st) in eval_fields rest st' ((l,v)::acc) end
                                                                in eval_fields fields s [] end
                            | Proj (lab, e) => let val (v, s') = eval'_cbn (e, s) in case v of Record fields => let fun find [] = raise Fail ("Label non trovata nella proiezione big-step: " ^ lab) | find ((l,v)::rest) = if l = lab then v else find rest in (find fields, s') end | _ => raise Fail "Proiezione su espressione non-record" end
                            | Let (x, t, e1, e2) => let val (v1, s1) = eval'_cbn (e1, s) in eval'_cbn (subst v1 x e2, s1) end
                            | LetCBN (x, t, e1, e2) => eval'_cbn (subst e1 x e2, s)
                            | Cast (t, e) => let val (v, s1) = eval'_cbn (e, s) in (case (t, v) of (RecordType targetFields, Record srcFields) => let fun find_field [] lab = NONE | find_field ((l,v)::rest) lab = if l = lab then SOME v else find_field rest lab fun build [] acc = (Record (rev acc), s1) | build ((lab, treq)::rest) acc = (case find_field srcFields lab of SOME fv => (case arg_type_of_value fv of SOME tv => if subtype tv treq then build rest ((lab, fv)::acc) else raise Fail ("Runtime: downcast fallito per campo '" ^ lab ^ "': atteso tipo " ^ (type_name treq) ^ ", ma ottenuto " ^ (type_name tv) ^ ". Valore sorgente del campo: " ^ printexp fv ^ ". Tipo target richiesto: " ^ (type_name t) ^ ".") | NONE => raise Fail ("Runtime: downcast fallito per campo '" ^ lab ^ "': tipo del campo sorgente non riconosciuto. Valore sorgente del campo: " ^ printexp fv ^ ".")) | NONE => (let val srcTypeStr = (case arg_type_of_value (Record srcFields) of SOME st => type_name st | NONE => "sconosciuto") in raise Fail ("Runtime: downcast fallito: il valore runtime non contiene il campo '" ^ lab ^ "' richiesto dal tipo target " ^ (type_name t) ^ " (valore sorgente: " ^ srcTypeStr ^ ")") end)) in build targetFields [] end | (_, _) => (case (t, v) of (Arrow (argT, resT), Fn (_, srcParamT, _)) => (if subtype argT srcParamT then (v, s1) else raise Fail ("Runtime: downcast fallito a tipo " ^ (type_to_string t) ^ ": parametro incompatibile. Il valore sorgente è una funzione con parametro " ^ (type_to_string srcParamT) ^ ", ma il contesto richiede una funzione che accetti " ^ (type_to_string argT) ^ ".\n" ^ "Per la controvarianza degli argomenti serve: " ^ (type_to_string argT) ^ " <: " ^ (type_to_string srcParamT))) | _ => if value_has_type v t then (v, s1) else (let val srcTypeStr = (case arg_type_of_value v of SOME st => type_to_string st | NONE => "sconosciuto") in raise Fail ("Runtime: downcast fallito a tipo " ^ (type_to_string t) ^ " da tipo " ^ srcTypeStr ^ ".\nValore sorgente: " ^ value_to_string v ^ ".\nControllo fallito: il valore runtime non è compatibile con il tipo target.") end))) end
        in eval'_cbn end;

fun comparaSemantiche (nome, exp, store) =
    let
        val _ = TextIO.print("\n---------- " ^ nome ^ " ----------\n")
        
        (* Esegui evaluate ed eval una sola volta ciascuno e cattura risultato o errore *)
        val (smallValOpt, smallErr) =
            (case (evaluate(exp, store)) of
                (r, st) => (SOME (r, st), NONE)
            ) handle Fail msg => (NONE, SOME msg)

        val (bigValOpt, bigErr) =
            (case (eval(exp, store)) of
                (r, st) => (SOME (r, st), NONE)
            ) handle Fail msg => (NONE, SOME msg)

        (* Costruisci stringhe di output basate sugli outcome catturati *)
        val smallResult = (case smallValOpt of
                SOME (r, st) => "Small-step: " ^ printexp(r) ^ " con store " ^ printstore(st)
              | NONE => "Small-step: (errore)")

        val bigResult = (case bigValOpt of
                SOME (r, st) => "Big-step: " ^ printexp(r) ^ " con store " ^ printstore(st)
              | NONE => "Big-step: (errore)")

        (* Determina se i risultati coincidono: due successi con stesso valore+store, oppure
           due errori con lo stesso messaggio. In tutti gli altri casi sono differenti. *)
        val same = (case (smallValOpt, bigValOpt, smallErr, bigErr) of
                (SOME (r1, s1), SOME (r2, s2), NONE, NONE) => (printexp r1 = printexp r2) andalso (printstore s1 = printstore s2)
              | (NONE, NONE, SOME m1, SOME m2) => (m1 = m2)
              | _ => false)

        val comparison = if same then "I risultati coincidono!" else "I risultati differiscono!"
    in
            (
            TextIO.print(smallResult ^ "\n");
            (case smallErr of NONE => () | SOME m => TextIO.print("  Errore small-step: " ^ m ^ "\n"));
            TextIO.print(bigResult ^ "\n");
            (case bigErr of NONE => () | SOME m => TextIO.print("  Errore big-step: " ^ m ^ "\n"));
            TextIO.print(comparison ^ "\n")
        )
    end;

(* Comparatori aggiuntivi per CBN: confronta small-step (esistente) con big-step CBN *)
fun comparaSemanticheCBN (nome, exp, store) =
    let
        val _ = TextIO.print("\n---------- " ^ nome ^ " (CBN) ----------\n")
        val (smallValOpt, smallErr) = (case (evaluate(exp, store)) of (r, st) => (SOME (r, st), NONE)) handle Fail msg => (NONE, SOME msg)
        val (cbnValOpt, cbnErr) = (case (eval_cbn(exp, store)) of (r, st) => (SOME (r, st), NONE)) handle Fail msg => (NONE, SOME msg)
        val smallResult = (case smallValOpt of SOME (r, st) => "Small-step(CBV): " ^ printexp(r) ^ " con store " ^ printstore(st) | NONE => "Small-step(CBV): (errore)")
        val cbnResult = (case cbnValOpt of SOME (r, st) => "Big-step(CBN): " ^ printexp(r) ^ " con store " ^ printstore(st) | NONE => "Big-step(CBN): (errore)")
        val same = (case (smallValOpt, cbnValOpt, smallErr, cbnErr) of (SOME (r1, s1), SOME (r2, s2), NONE, NONE) => (printexp r1 = printexp r2) andalso (printstore s1 = printstore s2) | (NONE, NONE, SOME m1, SOME m2) => (m1 = m2) | _ => false)
        val comparison = if same then "I risultati coincidono (CBV vs CBN)!" else "I risultati differiscono (CBV vs CBN)!"
    in
        (TextIO.print(smallResult ^ "\n"); (case smallErr of NONE => () | SOME m => TextIO.print("  Errore small-step: " ^ m ^ "\n")); TextIO.print(cbnResult ^ "\n"); (case cbnErr of NONE => () | SOME m => TextIO.print("  Errore CBN: " ^ m ^ "\n")); TextIO.print(comparison ^ "\n"))
    end;


(* 1. Operazioni Aritmetiche Semplici *)
val test1 = Op(Integer 5, Plus, Integer 3);  (* 5 + 3 *)
val store1 = [];
val _ = TextIO.print("\n===== Test Operazioni Aritmetiche Semplici =====\n");
val _ = printreduce(test1, store1);
comparaSemantiche("Operazioni Aritmetiche Semplici", test1, store1);

(* 2. Assegnamento e Dereferenziamento *)
val test2 = Seq(
                Assign("x", Integer 10), 
                Deref("x")
            );  (* x := 10; !x *)
val store2 = [("x", 0)];
val _ = TextIO.print("\n===== Test Assegnamento e Dereferenziamento =====\n");
val _ = printreduce(test2, store2);
comparaSemantiche("Assegnamento e Dereferenziamento", test2, store2);

(* 3. Esecuzione Sequenziale *)
(* x := 5; y := 10; z := (!x + !y) *)
val test3 = Seq(
                Assign("x", Integer 5), 
                Seq(
                    Assign("y", Integer 10),
                    Assign("z", Op(Deref("x"), Plus, Deref("y")))
                )
            );
val store3 = [("x", 0), ("y", 0), ("z", 0)];
val _ = TextIO.print("\n===== Test Esecuzione Sequenziale =====\n");
val _ = printreduce(test3, store3);
comparaSemantiche("Esecuzione Sequenziale", test3, store3);

(* 4. Condizionale (Ramo Vero) *)
(* if 5 >= 3 then x := 10 else x := 20 *)
val test4 = If(Op(Integer 5, GTEQ, Integer 3), 
                Assign("x", Integer 10), 
                Assign("x", Integer 20)
            );
val store4 = [("x", 0)];
val _ = TextIO.print("\n===== Test Condizionale (Ramo Vero) =====\n");
val _ = printreduce(test4, store4);
comparaSemantiche("Condizionale (Ramo Vero)", test4, store4);

(* 5. Somma tramite While *)
(* i := 3; sum := 0; while i >= 1 do sum := sum + i; i := i - 1 *)
val test5 = Seq(
                Assign("i", Integer 3),
                Seq(
                    Assign("sum", Integer 0),
                    While(Op(Deref("i"), GTEQ, Integer 1),
                        Seq(
                            Assign("sum", Op(Deref("sum"), Plus, Deref("i"))),
                            Assign("i", Op(Deref("i"), Plus, Integer ~1))
                        )
                    )
                )
            );
val store5 = [("i", 0), ("sum", 0)];
val _ = TextIO.print("\n===== Test Somma tramite While =====\n");
val _ = printreduce(test5, store5);
comparaSemantiche("Somma tramite While (sum = 6)", test5, store5);

(* 6. Scelta non deterministica *)
(* x := 0; (x := 1) ⊕ (x := 2) *)
val test6 = Seq(
                Assign("x", Integer 0),
                Choice(
                    Assign("x", Integer 1), 
                    Assign("x", Integer 2)
                )
            );
val store6 = [("x", 0)];
val _ = TextIO.print("\n===== Test Scelta non deterministica =====\n");
val _ = printreduce(test6, store6);
comparaSemantiche("Scelta non deterministica", test6, store6);

(* 7. Esecuzione Parallela (Race Condition) *)
(* x := 0; (x := !x + 1) || (x := !x + 2) *)
val test7 = Parallel(
                Assign("x", Op(Deref("x"), Plus, Integer 1)),
                Assign("x", Op(Deref("x"), Plus, Integer 2))
            );
val store7 = [("x", 0)];
val _ = TextIO.print("\n===== Test Esecuzione Parallela (Race Condition) =====\n");
val _ = printreduce(test7, store7);
comparaSemantiche("Esecuzione Parallela (Race Condition)", test7, store7);

(* 8. Await con condizione *)
(* flag := 0; (flag := 1) || await !flag >= 1 protect x := 42; flag := 0 end; !x *)
val test8 = Seq(
                Parallel(
                    Assign("flag", Integer 1),
                    Await(Op(Deref("flag"), GTEQ, Integer 1),
                        Seq(
                            Assign("x", Integer 42),
                            Assign("flag", Integer 0)
                        )
                    )
                ),
                Deref("x")
            );
val store8 = [("flag", 0), ("x", 0)];
val _ = TextIO.print("\n===== Test Await con condizione =====\n");
val _ = printreduce(test8, store8);
comparaSemantiche("Await con condizione", test8, store8);

(* 9. Aggiornamenti simultanei protetti da Mutex *)
(* mutex := 1; count := 0;
   (await mutex >= 1 protect mutex := 0; count := count + 1; mutex := 1 end)
   ||
   (await mutex >= 1 protect mutex := 0; count := count + 2; mutex := 1 end) 
*)
val test9 = 
    let
        val initVars = Seq(Assign("mutex", Integer 1), Assign("count", Integer 0))
        val process1 = 
            Seq(
                Await(Op(Deref("mutex"), GTEQ, Integer 1), 
                    Seq(
                        Assign("mutex", Integer 0),
                        Seq(
                            Assign("count", Op(Deref("count"), Plus, Integer 1)),
                            Assign("mutex", Integer 1)
                        )
                    )
                ),
                Skip
            )
        val process2 = 
            Seq(
                Await(Op(Deref("mutex"), GTEQ, Integer 1), 
                    Seq(
                        Assign("mutex", Integer 0),
                        Seq(
                            Assign("count", Op(Deref("count"), Plus, Integer 2)),
                            Assign("mutex", Integer 1)
                        )
                    )
                ),
                Skip
            )
    in
        Seq(initVars, Parallel(process1, process2))
    end;
val store9 = [("mutex", 0), ("count", 0)];
val _ = TextIO.print("\n===== Test Aggiornamenti simultanei protetti da Mutex =====\n");
val _ = printreduce(test9, store9);
comparaSemantiche("Aggiornamenti simultanei protetti da Mutex", test9, store9);

(* let y : int = 1 + 2 in !x + y *)
val testLet1 = Let("y", int, Op(Integer 1, Plus, Integer 2), 
                   Op(Deref("x"), Plus, Var("y")));
val storeLet1 = [("x", 10)];
val _ = TextIO.print("\n===== Test Let =====\n");
val _ = printreduce(testLet1, storeLet1);

comparaSemantiche("Let", testLet1, storeLet1);

(* (fn x : int => x + 1) 8 *)
val testFn1 = App(Fn("x", int, Op(Var("x"), Plus, Integer 1)), Integer 8);
val storeFn1 = [];
val _ = TextIO.print("\n===== Test Applicazione di Funzione =====\n");
val _ = printreduce(testFn1, storeFn1);

comparaSemantiche("Applicazione di Funzione", testFn1, storeFn1);

(* let inc : int -> int = fn x : int => x + 1 in inc 5 *)
val testHOF = Let("inc", Arrow(int, int), 
                  Fn("x", int, Op(Var("x"), Plus, Integer 1)),
                  App(Var("inc"), Integer 5));
val storeHOF = [];
val _ = TextIO.print("\n===== Test Funzioni di ordine superiore =====\n");
val _ = printreduce(testHOF, storeHOF);

comparaSemantiche("Funzioni di ordine superiore", testHOF, storeHOF);

(* let temp : int = !x in (x := temp + 10; temp) *)
val testLetState = Let("temp", int, Deref("x"),
                       Seq(Assign("x", Op(Var("temp"), Plus, Integer 10)),
                           Var("temp")));
val storeLetState = [("x", 5)];
val _ = TextIO.print("\n===== Test Let con State =====\n");
val _ = printreduce(testLetState, storeLetState);

comparaSemantiche("Let con State", testLetState, storeLetState);

(* Test di tipo errato: applicazione di funzione con argomento sbagliato *)
(* let y : int = 5 in (fn x : int => x + 1) (y >= 0) *)
val testBadApp = Let("y", int, Integer 5,
                      App(Fn("x", int, Op(Var("x"), Plus, Integer 1)),
                          Op(Var("y"), GTEQ, Integer 0)));
val storeBadApp = [];
val _ = TextIO.print("\n===== Test Applicazione di Funzione con Argomento Sbagliato =====\n");
val _ = printreduce(testBadApp, storeBadApp);

comparaSemantiche("Applicazione di Funzione con Argomento Sbagliato", testBadApp, storeBadApp);


(* Test con record e proiezione *)
(* 
let r : {flag:bool, n:int} = {flag=true, n=5} in
    (fn rec : {flag:bool, n:int} => if #flag rec then #n rec + 1 else 0) r 
*)
val recordProg =
    Let("r", RecordType [("flag", bool), ("n", int)],
        Record([("flag", Boolean true), ("n", Integer 5)]),
        App(
            Fn("rec", RecordType [("flag", bool), ("n", int)],
                If(Proj("flag", Var "rec"), Op(Proj("n", Var "rec"), Plus, Integer 1), Integer 0)
            ),
            Var "r"
        )
    );

val store_recordProg = [];
val _ = TextIO.print("\n===== Test Programma con record e proiezione =====\n");
val _ = printreduce(recordProg, store_recordProg);
comparaSemantiche("Programma con record e proiezione", recordProg, store_recordProg);

(* let r : {a:int,b:int} = {a=5,b=10} in #a (cast r) *)
val castTest = Let("r", RecordType [("a", int), ("b", int)],
                    Record([("a", Integer 5), ("b", Integer 10)]),
                    Proj("a", Cast(RecordType [("a", int)], Var "r"))
                );
val store_castTest = [];
val _ = TextIO.print("\n===== Test Downcast Record =====\n");
val _ = printreduce(castTest, store_castTest);

comparaSemantiche("Downcast Record", castTest, store_castTest);


(* Usa f con tipo {p:int} -> {a:int}    (covarianza sul risultato) *)
(* let f : {p:int} -> {a:int,b:int} = fn x : {p:int} => {a=#p x, b=28} in ( f {p=7} ) *)
val fDef = Let("f", Arrow(RecordType [("p", int)], RecordType [("a", int),("b", int)]),
                Fn("x", RecordType [("p", int)], Record([("a", Proj("p", Var "x")), ("b", Integer 28)])),
                App(Var "f", Record([("p", Integer 7)]))
            );
val store_fDef = [];
val _ = TextIO.print("\n===== Test Sottotipaggio su Funzione (risultato covariante) =====\n");
val _ = printreduce(fDef, store_fDef);
comparaSemantiche("Sottotipaggio su Funzione (risultato covariante)", fDef, store_fDef);

(* Esempio: controvarianza di funzione sull'argomento - accetta una funzione che richiede un argomento di supertipo dove è necessario un sottotipo *)
(* l'uso di g di tipo {p:int} -> {a:int}  NON dovrebbe essere consentito (la controvarianza degli argomenti lo impedisce).
Mostreremo invece un caso di controvarianza valido: un consumatore che si aspetta {p:int} -> {a:int} può accettare una funzione il cui parametro è un supertipo di {p:int}
*)
(* let g : {p:int,q:int} -> {a:int} = fn x:{p:int,q:int} => {a=#p x} in ( g {p=9,q=1} ) *)
val gProg = Let("g", Arrow(RecordType [("p", int),("q", int)], RecordType [("a", int)]),
                Fn("x", RecordType [("p", int),("q", int)], Record([("a", Proj("p", Var "x"))])),
                     (* Tentiamo di usare g in un contesto che richiede una funzione di tipo {p:int} -> {a:int}.
                         Ricordare la regola sulle frecce: Arrow(A1,R1) <: Arrow(A2,R2) se A2 <: A1 (controvarianza
                         sugli argomenti) e R1 <: R2 (covarianza sui risultati). Qui mostriamo sia il caso diretto
                         di applicazione sia il caso in cui è necessario un cast per adattare una funzione il cui
                         parametro ha un tipo "più grande" (più ricco) al tipo richiesto "più piccolo" (più specifico).
                     *)
                App(Var "g", Record([("p", Integer 9), ("q", Integer 1)]))
            );
val store_gProg = [];
val _ = TextIO.print("\n===== Test Controvarianza su Funzione (applicazione) =====\n");
val _ = printreduce(gProg, store_gProg);
comparaSemantiche("Controvarianza su Funzione (applicazione)", gProg, store_gProg);

(* let g : {p:int} -> {a:int} = fn x:{p:int} => {a=#p x} in ( g {p=9,q=1} ) *)
val validContravariantUse = Let("g", Arrow(RecordType [("p", int)], RecordType [("a", int)]),
                Fn("x", RecordType [("p", int)], Record([("a", Proj("p", Var "x"))])),
                App(Cast(Arrow(RecordType [("p", int)], RecordType [("a", int)]), Var "g"), Record([("p", Integer 9), ("q", Integer 1)]))
            );
val store_validContravariantUse = [];
val _ = TextIO.print("\n===== Test Controvarianza su Funzione (uso valido) =====\n");
val _ = printreduce(validContravariantUse, store_validContravariantUse);

comparaSemantiche("Controvarianza su Funzione (uso valido)", validContravariantUse, store_validContravariantUse);

(* 
let hof : ( {p:int} -> {a:int} ) -> int = fn h => (h {p=3}).a + 1 in
    let bigfun : {p:int,q:int} -> {a:int,b:int} = fn x => {a=#p x, b=0} in
        hof (cast bigfun)
    end
end
*)
val hofProg = Let("hof", Arrow(Arrow(RecordType [("p", int)], RecordType [("a", int)]), int),
                Fn("h", Arrow(RecordType [("p", int)], RecordType [("a", int)]),
                    Op(Proj("a", App(Var "h", Record([("p", Integer 3)]))), Plus, Integer 1)
                ),
                Let("bigfun", Arrow(RecordType [("p", int),("q", int)], RecordType [("a", int),("b", int)]),
                    Fn("x", RecordType [("p", int),("q", int)], Record([("a", Proj("p", Var "x")), ("b", Integer 0)])),
                    App(Var "hof", Cast(Arrow(RecordType [("p", int)], RecordType [("a", int)]), Var "bigfun"))
                )
            );
val store_hofProg = [];
val _ = TextIO.print("\n===== Test Sottotipaggio di Funzioni di Ordine Superiore (dovrebbe fallire) =====\n");
val _ = printreduce(hofProg, store_hofProg);
comparaSemantiche("Sottotipaggio di Funzioni di Ordine Superiore (dovrebbe fallire)", hofProg, store_hofProg);

(* Test di cast negativo a runtime: prova a convertire {a:int} in {a:int,b:int} 
(dovrebbe fallire in fase di esecuzione) *)
(* let r : {a:int} = {a=1} in #b (cast r) *)
val badCast = Let("r", RecordType [("a", int)], Record([("a", Integer 1)]),
                  Proj("b", Cast(RecordType [("a", int),("b", int)], Var "r"))
                );
val store_badCast = [];
val _ = TextIO.print("\n===== Test Cattivo Downcast (dovrebbe fallire) =====\n");
val _ = (printreduce(badCast, store_badCast));
comparaSemantiche("Cattivo Downcast (dovrebbe fallire)", badCast, store_badCast);


(* 1) Let vs LetCBN: con call-by-value il valore viene valutato e poi sostituito;
    con call-by-name l'espressione viene sostituita direttamente.
    Qui mostriamo un esempio con record che ha campi extra: in CBN la
    sostituzione mantiene il record intero (poi proiezioni funzionano),
    mentre in CBV possiamo fare un cast prima di passarlo se necessario.
*)
val testLetCBN = LetCBN("g", Arrow(RecordType [("p", int)], RecordType [("a", int)]),
              Fn("x", RecordType [("p", int)], Record([("a", Proj("p", Var "x"))])),
              AppCBN(Var "g", Record([("p", Integer 9), ("q", Integer 1)]))
            );
val store_testLetCBN = [];
val _ = TextIO.print("\n===== Test LetCBN/AppCBN (esempio controvarianza) =====\n");
val _ = printreduce(testLetCBN, store_testLetCBN);
comparaSemanticheCBN("Controvarianza CBN esempio", testLetCBN, store_testLetCBN);

(* 2) Confronto esplicito tra CBV e CBN su un esempio semplice di sostituzione non valutata *)
val cbv_vs_cbn_let = Let("y", RecordType [("a", int)], Record([("a", Integer 1), ("b", Integer 2)]), Proj("a", Var "y"));
val cbn_vs_cbv_letcbn = LetCBN("y", RecordType [("a", int)], Record([("a", Integer 1), ("b", Integer 2)]), Proj("a", Var "y"));
val _ = TextIO.print("\n===== Confronto CBV vs CBN su let/letcbn =====\n");
val _ = printreduce(cbv_vs_cbn_let, []);
val _ = printreduce(cbn_vs_cbv_letcbn, []);
comparaSemantiche("CBV let vs CBN letcbn (esempio semplice)", cbv_vs_cbn_let, []);
comparaSemanticheCBN("CBV vs CBN (letcbn) confronto", cbn_vs_cbv_letcbn, []);

(* ================================ *)
(* Test alpha-conversion per subst *)
(* Dimostriamo che la sostituzione evita la cattura: sostituiamo (Var "y") in (fn x => fn y => x)
    se non ci fosse alpha-conversion otterremmo una cattura; con alpha-conversion il binder interno viene rinominato. *)
val alpha_test = App(Fn("f", Arrow(int,int), Fn("x", int, Fn("y", int, Var "x"))), Var "z");
(* Ma costruire un vero test che mostri capture richiede una sostituzione manuale: proviamo (fn x => fn y => x) [y := Var "y2"] *)
val capture_prog = AppCBN(Fn("x", int, Fn("y", int, Var "x")), Var "y");
(* Dopo la beta-reduction naive avremmo Fn("y", int, Var "y") che sarebbe catturato; con alpha-conversion il binder interno verrà rinominato. *)
val _ = TextIO.print("\n===== Test Alpha-conversion (evitare cattura) =====\n");
val _ = printreduce(capture_prog, []);

(* Esplicito test che mostra differenza CBV vs CBN con effetti collaterali: un argomento che incrementa una locazione *)
(* arg := (x := x + 1; !x) *)
(* La variabte CBN duplica l'argomento, causando l'incremento di avvenire più volte se sostituito non valutato. *)
(* Utilizziamo una locazione globale "a" nello store e costruiamo due programmi: uno utilizza CBV (App) e uno utilizza CBN (AppCBN). *)

(* CBV: valuta l'argomento una sola volta, quindi calcola x + x -> incrementa una volta
   CBN: sostituisce l'argomento non valutato in entrambe le occorrenze di x -> incrementa due volte *)

(* 
a := 0; 
(fn x:int => x + x) ( (a := a + 1); !a ) 
*)
val cbv_arg_prog = Seq(
    Assign("a", Integer 0),
    App(Fn("x", int, Op(Var("x"), Plus, Var("x"))),
        Seq(Assign("a", Op(Deref("a"), Plus, Integer 1)), Deref("a"))
    )
);

(*
a := 0;
( CBN: fn x:int => x + x ) ( (a := a + 1); !a )
*)
val cbn_arg_prog = Seq(
    Assign("a", Integer 0),
    AppCBN(Fn("x", int, Op(Var("x"), Plus, Var("x"))),
        Seq(
            Assign("a", Op(Deref("a"), Plus, Integer 1)), Deref("a")
        )
    )
);

val _ = TextIO.print("\n===== Test CBV vs CBN con effetti collaterali =====\n");
val _ = (printreduce(cbv_arg_prog, [("a",0)]));
val _ = (printreduce(cbn_arg_prog, [("a",0)]));
comparaSemantiche("CBV arg effects", cbv_arg_prog, [("a",0)]);
comparaSemanticheCBN("CBN arg effects", cbn_arg_prog, [("a",0)]);

quit();