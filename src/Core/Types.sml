(* =============================================================================
 * Scopo: Definizioni di Tipi per il Sistema di Tipi
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo definisce i tipi fondamentali usati dal type checker e dai
 * valutatori. Include le definizioni dei tipi del linguaggio (type_L1), i tipi
 * per le locazioni di memoria, e le strutture dati per gli ambienti di typing.
 * 
 * ===== COMPONENTI PRINCIPALI =====
 *
 * 1. Tipi del Linguaggio (type_L1):
 *    - Tipi base: int, bool, unit
 *    - Arrow: tipi funzione T1 -> T2
 *    - RecordType: tipi record strutturali
 *
 * 2. Tipi delle Locazioni (type_loc):
 *    - intref: riferimenti mutabili a interi
 *
 * 3. Ambienti (Environments):
 *    - typeEnv: mappa locazioni a type_loc
 *    - varEnv: mappa variabili a type_L1
 *    - store: mappa locazioni a valori runtime
 *
 * Design:
 *   Il sistema di tipi supporta sottotipizzazione strutturale per record e
 *   controvarianza/covarianza per funzioni, implementata nel modulo Subtyping.
 * ============================================================================= *)

structure Types = struct
    
    (* Tipo per rappresentare locazioni di memoria
     * Le locazioni sono nomi simbolici (stringhe) per celle di memoria
     *)
    type loc = string;

    (* Tipi del linguaggio per il type checker
     * 
     * Descrizione:
     *   Rappresentazione dei tipi statici del linguaggio, usati dal type
     *   checker per verificare correttezza dei programmi prima dell'esecuzione.
     * 
     * Costruttori:
     *   - int: Tipo degli interi
     *   - unit: Tipo vuoto (come void), valore: Skip
     *   - bool: Tipo dei booleani
     *   - Arrow (T1, T2): Tipo funzione da T1 a T2
     *   - RecordType fields: Tipo record con campi etichettati
     *     * fields = lista di (etichetta : string, tipo : type_L1)
     *     * Ordine non significativo per equivalenza
     *     * Supporta sottotipizzazione width/depth/permutation
     *)
    datatype type_L1 =
            int                                      (* Tipo intero *)
            | unit                                   (* Tipo unità (void) *)
            | bool                                   (* Tipo booleano *)
            | Arrow of type_L1 * type_L1             (* Tipo funzione T1 -> T2 *)
            | RecordType of (string * type_L1) list  (* Tipo record: lista ordinata di (etichetta, tipo) *)

    (* Tipi per locazioni di memoria
     * 
     * Descrizione:
     *   Classifica il tipo di valore memorizzato in una locazione.
     *   Usato dal type checker per verificare operazioni su riferimenti.
     * 
     * Costruttori:
     *   - intref: Riferimento mutabile a un valore intero
     * 
     * Nota:
     *   Attualmente supporta solo riferimenti a interi. Potrebbe essere
     *   esteso per supportare altri tipi di riferimenti.
     *)
    datatype type_loc =
        intref  (* Riferimento a un intero *)

    (* Ambiente dei tipi per locazioni
     * 
     * Tipo: (loc * type_loc) list
     * 
     * Scopo:
     *   Mappa ogni locazione al suo tipo. Usato dal type checker per
     *   verificare che le operazioni di dereferenziazione e assegnamento
     *   siano type-safe.
     *)
    type typeEnv = (loc * type_loc) list

    (* Ambiente dei tipi per variabili
     * 
     * Tipo: (string * type_L1) list
     * 
     * Scopo:
     *   Mappa nomi di variabili ai loro tipi. Usato dal type checker per
     *   verificare che le variabili siano usate in modo consistente con
     *   i loro tipi dichiarati o inferiti.
     * 
     * Utilizzo:
     *   - Type checking di espressioni con variabili libere
     *   - Verifica di compatibilità in binding (let, fn)
     *   - Supporto per polimorfismo parametrico (se implementato)
     *)
    type varEnv = (string * type_L1) list

    (* Store (memoria runtime)
     * 
     * Tipo: (loc * int) list
     * 
     * Scopo:
     *   Rappresenta lo stato della memoria a runtime come lista associativa
     *   di coppie (locazione, valore). Attualmente supporta solo valori interi.
     * 
     * Comportamento:
     *   - Ricerca: lookup nel modulo Store
     *   - Aggiornamento: update nel modulo Store (funzionale, non distruttivo)
     * 
     * Nota:
     *   Lo store è immutabile (funzionale). Ogni update produce un nuovo store.
     *)
    type store = (loc * int) list
end;
