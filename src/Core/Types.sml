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
 * 2. Tipi delle Locazioni (Ref type_L1):
 *    - Ref T: riferimenti mutabili a valori di tipo T (ref T)
 *
 * 3. Ambienti (Environments):
 *    - typeEnv: mappa locazioni a type_L1
 *    - varEnv: mappa variabili a type_L1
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
            | Ref of type_L1                         (* Riferimento mutabile a un valore di tipo T (ref T) *)

    (* Ambiente dei tipi per locazioni
     * 
     * Tipo: (loc * type_L1) list
     * 
     * Scopo:
     *   Mappa ogni locazione al suo tipo. Usato dal type checker per
     *   verificare che le operazioni di dereferenziazione e assegnamento
     *   siano type-safe. Le locazioni hanno tipo Ref T.
     *)
    type typeEnv = (loc * type_L1) list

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
end;
