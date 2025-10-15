(* =============================================================================
 * Scopo: Cast di Valori Runtime e Controllo Dinamico dei Tipi
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo gestisce le operazioni di cast (coercizione) e validazione di
 * tipo a runtime. Fornisce meccanismi per downcast sicuri e controlli di tipo
 * dinamici per applicazioni funzione, essenziali per la semantica con sottotipi.
 * 
 * ===== FUNZIONALITÀ PRINCIPALI =====
 *
 * 1. Downcast di Valori (value_cast_to_type):
 *    - Converte valori a tipi più specifici
 *    - Verifica compatibilità runtime
 *    - Supporta record (width subsumption reversal)
 *    - Supporta funzioni (controvarianza parametri)
 *
 * 2. Applicazione con Type Check (check_and_apply_fn_value):
 *    - Verifica compatibilità tipo argomento con parametro funzione
 *    - Esegue beta-reduction se compatibile
 *    - Centralizza logica di applicazione per consistenza
 *
 * Sicurezza:
 *   I cast falliscono con messaggi di errore dettagliati se i tipi sono
 *   incompatibili, prevenendo type errors a runtime.
 * ============================================================================= *)

structure Casts = struct
    
    (* Esegue downcast di valore a tipo target
     * 
     * Scopo: Convertire un valore a un tipo più specifico con controlli runtime
     * 
     * Parametri:
     *   - t: Tipo target del cast
     *   - v: Valore da castare
     * Restituisce: Valore castato (potenzialmente con campi rimossi per record)
     * Solleva: Fail con messaggio dettagliato se cast non valido
     * 
     * Comportamento:
     *   - Record: verifica che v contenga almeno i campi richiesti da t
     *             con tipi compatibili, rimuove campi extra (width reversal)
     *   - Arrow: verifica controvarianza parametri
     *   - Altri: verifica uguaglianza strutturale
     * 
     * Semantica Cast Record:
     *   Un record con più campi può essere castato a record con meno campi
     *   (reversing width subsumption). Verifica che ogni campo richiesto
     *   esista nel valore e abbia tipo compatibile via subtyping.
     *)
    fun value_cast_to_type (t, v) = (
        case (t, v) of
            (Types.RecordType targetFields, Syntax.Record srcFields) => (
                let fun find_field [] lab = NONE
                        | find_field ((l,v)::rest) lab = if l = lab then SOME v else find_field rest lab
                    fun build [] acc = Syntax.Record (List.rev acc)
                        | build ((lab, treq)::rest) acc = (
                            case find_field srcFields lab of
                                SOME fv => (
                                    case Values.arg_type_of_value fv of
                                        SOME tv => 
                                            if Subtyping.subtype tv treq then 
                                                build rest ((lab, fv)::acc)
                                            else 
                                                raise Fail (
                                                    "Runtime: downcast fallito per campo '" ^ lab ^ "': atteso tipo '" ^ (PrintType.type_name treq) ^ "', ma ottenuto '" ^ (PrintType.type_name tv) ^ "'. Valore sorgente del campo: " ^ Values.value_to_string fv ^ "."
                                                )
                                        | NONE => raise Fail (
                                            "Runtime: downcast fallito per campo '" ^ lab ^ "': tipo del campo sorgente non riconosciuto. Valore sorgente del campo: '" ^ Values.value_to_string_typed NONE fv ^ "'."
                                        )
                                )
                                | NONE => (
                                    let 
                                        val srcTypeStr = (case Values.arg_type_of_value (Syntax.Record srcFields) of SOME st => PrintType.type_name st | NONE => "sconosciuto")
                                    in 
                                        raise Fail (
                                            "Runtime: downcast fallito: il valore runtime non contiene il campo '" ^ lab ^ "' richiesto dal tipo target '" ^ (PrintType.type_name t) ^ "' (valore sorgente: '" ^ srcTypeStr ^ "')"
                                        )
                                    end
                                )
                        )
                in build targetFields [] end
            )
            | (Types.Arrow (argT, resT), Syntax.Fn (_, srcParamT, _)) => (
                if Subtyping.subtype argT srcParamT then v
                else 
                    raise Fail (
                        "Runtime: downcast fallito a tipo '" ^ (PrintType.type_name t) ^ "': parametro incompatibile. Il valore sorgente è una funzione con parametro '" ^ (PrintType.type_name srcParamT) ^ "', ma il contesto richiede una funzione che accetti '" ^ (PrintType.type_name argT) ^ "'."
                    )
                )
            (* Locazioni sono già tipizzate - accettale per i tipi ref *)
            | (Types.Ref _, Syntax.Loc _) => v
            | (_, _) => (
                case Values.arg_type_of_value v of
                    NONE => raise Fail ("Runtime: downcast fallito: argomento non riconosciuto")
                    | SOME tv => 
                        if tv = t then v 
                        else raise Fail (
                            "Runtime: downcast fallito a tipo '" ^ (PrintType.type_name t) ^ "' da tipo '" ^ (PrintType.type_name tv) ^ "'."
                        )
            )
        )
    (* Verifica tipo argomento e applica funzione (beta-reduction)
     * 
     * Scopo: Centralizzare la logica di applicazione funzione con type checking
     *        runtime, garantendo che gli argomenti siano compatibili con i
     *        parametri delle funzioni prima della sostituzione
     * 
     * Parametri:
     *   - f: Valore funzione (deve essere Fn)
     *   - v: Valore argomento da applicare
     *   - s: Store corrente
     * Restituisce: SOME (body con v sostituito, store) se applicazione valida
     * Solleva: Fail se f non è funzione o se tipo argomento incompatibile
     * 
     * Comportamento:
     *   1. Verifica che f sia effettivamente una Fn
     *   2. Usa value_cast_to_type per verificare/castare v al tipo parametro
     *   3. Se cast riesce, esegue beta-reduction: [v/x]body
     *   4. Restituisce espressione sostituita con store invariato
     * 
     * Correttezza:
     *   Delega a value_cast_to_type per controlli completi inclusa controvarianza
     *   per funzioni di ordine superiore. Se value_cast_to_type solleva Fail,
     *   l'eccezione propaga con messaggio di errore dettagliato.
     * 
     * Utilizzo:
     *   Usata da tutti i valutatori per applicazioni funzione, garantendo
     *   consistenza nei controlli di tipo runtime tra strategie diverse.
     *)
    fun check_and_apply_fn_value (f, v, s) =
        (case f of
            Syntax.Fn (x, t, body) => (
                let val v' = value_cast_to_type (t, v)
                in SOME (Substitution.subst v' x body, s) end
            )
            | _ => raise Fail "Applicazione non su funzione"
        )
    
end;
