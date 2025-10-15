(* =============================================================================
 * Scopo: Abstract Syntax Tree (AST) e Definizioni Sintattiche
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo definisce la sintassi astratta completa del linguaggio tramite
 * datatype SML. Rappresenta tutti i costrutti del linguaggio: espressioni
 * aritmetiche, booleane, funzionali, imperative, concorrenti e con sottotipi.
 * 
 * ===== CATEGORIE DI COSTRUTTI =====
 *
 * 1. Valori Primitivi:
 *    - Integer, Boolean
 *
 * 2. Operatori:
 *    - Aritmetici: Plus, Minus, Times, Div, Mod
 *    - Confronto: Eq, NEQ, LT, LTEQ, GT, GTEQ
 *    - Booleani: And, Or, Not
 *
 * 3. Costrutti Funzionali:
 *    - Fn (lambda), App (applicazione)
 *    - Let, LetCBN (let bindings)
 *    - Fix, FixV, Rec, RecV (ricorsione)
 *
 * 4. Costrutti Imperativi:
 *    - Assign, Deref (riferimenti mutabili)
 *    - Seq (sequenza), While
 *    - Skip (no-op)
 *
 * 5. Costrutti Concorrenti:
 *    - Parallel (esecuzione parallela)
 *    - Choice (scelta non-deterministica)
 *    - Await (sincronizzazione atomica)
 *
 * 6. Record e Sottotipi:
 *    - Record (record di campi)
 *    - Proj (proiezione di campo)
 *    - Cast (downcast di tipo)
 * ============================================================================= *)

structure Syntax = struct
    
    (* Operatori binari supportati nel linguaggio
     * 
     * Categorie:
     *   - Aritmetici: Plus, Minus, Times, Div, Mod
     *   - Confronto: Eq, NEQ, LT, LTEQ, GT, GTEQ
     *   - Booleani: And, Or
     *)
    datatype oper = Plus      (* + *)
                  | Minus     (* - *)
                  | Times     (* * *)
                  | Div       (* / *)
                  | Mod       (* % *)
                  | Eq        (* = *)
                  | NEQ       (* != *)
                  | LT        (* < *)
                  | LTEQ      (* <= *)
                  | GT        (* > *)
                  | GTEQ      (* >= *)
                  | And       (* && *)
                  | Or        (* || *)

    (* L'albero di sintassi astratta del linguaggio *)
    datatype expr =
        Integer of int                             (* Letterale intero (es. 5) *)
        | Boolean of bool                          (* Letterale booleano (es. true) *)
        | Op of expr * oper * expr                 (* Operazione binaria (es. x + y) *)
        | Not of expr                              (* Operatore logico unario: not e *)
        | If of expr * expr * expr                 (* Espressione condizionale (if e1 then e2 else e3) *)
        | Assign of expr * expr                    (* Assegnamento (e1 := e2) *)
        | Deref of expr                            (* Dereferenziazione (!e) *)
        | Loc of string                            (* Letterale di locazione (l) *)
        | Ref of expr                              (* Allocazione riferimento (ref e) *)
        | Skip                                     (* Istruzione nulla *)
        | Seq of expr * expr                       (* Composizione sequenziale (e1; e2) *)
        | While of expr * expr                     (* Ciclo while (while e1 do e2) *)
        | Choice of expr * expr                    (* Scelta non-deterministica (e1 ⊕ e2) *)
        | Parallel of expr * expr                  (* Esecuzione parallela (e1 || e2) *)
        | Await of expr * expr                     (* Esecuzione atomica con guardia (await e1 protect e2 end) *)
        | Record of (string * expr) list           (* Record: lista ordinata di (etichetta, espressione) *)
        | Proj of string * expr                    (* Proiezione: #label e *)
        | Cast of type_L1 * expr                   (* Downcast: (T) e *)
        | Var of string                            (* Variabile x *)
        | Fn of string * type_L1 * expr            (* fn x : T => e *)
        | App of expr * expr                       (* Applicazione di funzione e1 e2 *)
        | AppCBN of expr * expr                    (* Applicazione call-by-name: non valutiamo l'argomento, sostituiamo direttamente *)
        | Let of string * type_L1 * expr * expr    (* let x : T = e1 in e2 *)
        | LetCBN of string * type_L1 * expr * expr (* let call-by-name: non valutare e1, sostituire direttamente *)
        | Fix of expr                              (* Operatore di punto fisso (CBN) *)
        | FixV of expr                             (* Operatore di punto fisso per CBV (ritarda il riferimento ricorsivo) *)
        | Rec of string * expr                     (* Zucchero sintattico: rec f.B  (CBN) - B = fn x => ... *)
        | RecV of string * expr                    (* Zucchero sintattico: rec_v f.B (CBV) - B = fn x => ... *)
end;
