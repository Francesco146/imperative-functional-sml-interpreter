(* Definizioni di Tipi *)

structure Types = struct
    (* Tipo per le locazioni (riferimenti) sono rappresentate come stringhe *)
    type loc = string;

    (* Tipi per il type checker *)
    datatype type_L1 =
            int                                      (* Tipo intero *)
            | unit                                   (* Tipo unità (void) *)
            | bool                                   (* Tipo booleano *)
            | Arrow of type_L1 * type_L1             (* Tipo funzione T1 -> T2 *)
            | RecordType of (string * type_L1) list  (* Tipo record: lista ordinata di (etichetta, tipo) *)

    (* Tipi delle locazioni *)
    datatype type_loc =
        intref  (* Riferimento a un intero *)

    (* Ambiente dei tipi: mappa le locazioni ai loro tipi *)
    type typeEnv = (loc * type_loc) list

    (* Aggiungi gli ambienti delle variabili per supportare le variabili delle funzioni *)
    (* Per prima cosa, aggiungi un nuovo tipo per gli ambienti delle variabili *)
    type varEnv = (string * type_L1) list

    (* Lo store rappresenta lo stato della memoria: una lista di coppie locazione-valore *)
    type store = (loc * int) list
end;
