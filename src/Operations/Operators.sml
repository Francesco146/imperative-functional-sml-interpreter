(* =============================================================================
 * Scopo: Operatori Condivisi - Funzioni Pure per Operazioni Runtime
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo implementa tutte le operazioni binarie e unarie del linguaggio
 * come funzioni pure che operano direttamente sui valori runtime. Centralizza
 * la logica degli operatori per garantire comportamento consistente attraverso
 * tutte le strategie di valutazione.
 * 
 * ===== FUNZIONALITÀ PRINCIPALI =====
 *
 * 1. Operatori Aritmetici:
 *    - Plus, Minus, Times, Div, Mod
 *    - Operano su interi, con controllo divisione per zero
 *
 * 2. Operatori di Confronto:
 *    - Eq, NEQ, LT, LTEQ, GT, GTEQ
 *    - Supportano interi, booleani e record
 *
 * 3. Operatori Booleani:
 *    - And, Or (binari)
 *    - Not (unario)
 *
 * 4. Dispatch Centralizzato:
 *    - apply_operator: funzione dispatcher per tutti gli operatori
 *    - Garantisce applicazione consistente
 * ============================================================================= *)

structure Operators = struct
    
    (* =========================================================================
     * OPERATORI ARITMETICI
     * ========================================================================= *)
    
    (* Applica operatore Plus su due interi
     * 
     * Scopo: Addizione di due valori interi
     * 
     * Parametri:
     *   - (Integer n1, Integer n2): Coppia di valori interi
     * Restituisce: Integer (n1 + n2)
     * Solleva: Fail se gli operandi non sono entrambi interi
     *)
    fun apply_plus (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Integer (n1 + n2)
      | apply_plus (v1, v2) = 
          raise Fail ("L'operatore Plus richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* Applica operatore Minus su due interi
     * 
     * Scopo: Sottrazione di due valori interi
     * 
     * Parametri:
     *   - (Integer n1, Integer n2): Coppia di valori interi
     * Restituisce: Integer (n1 - n2)
     * Solleva: Fail se gli operandi non sono entrambi interi
     *)
    fun apply_minus (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Integer (n1 - n2)
      | apply_minus (v1, v2) = 
          raise Fail ("L'operatore Minus richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* Applica operatore Times su due interi
     * 
     * Scopo: Moltiplicazione di due valori interi
     * 
     * Parametri:
     *   - (Integer n1, Integer n2): Coppia di valori interi
     * Restituisce: Integer (n1 * n2)
     * Solleva: Fail se gli operandi non sono entrambi interi
     *)
    fun apply_times (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Integer (n1 * n2)
      | apply_times (v1, v2) = 
          raise Fail ("L'operatore Times richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* Applica operatore Div su due interi
     * 
     * Scopo: Divisione intera di due valori interi
     * 
     * Parametri:
     *   - (Integer n1, Integer n2): Coppia di valori interi
     * Restituisce: Integer (n1 div n2)
     * Solleva: Fail se divisore è zero o se gli operandi non sono entrambi interi
     *)
    fun apply_div (Syntax.Integer n1, Syntax.Integer 0) = 
          raise Fail ("Divisione per zero.\n" ^
                      "  Dividendo: " ^ Int.toString n1 ^ "\n" ^
                      "  Divisore:  0")
      | apply_div (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Integer (n1 div n2)
      | apply_div (v1, v2) = 
          raise Fail ("L'operatore Div richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* Applica operatore Mod su due interi
     * 
     * Scopo: Modulo (resto della divisione intera) di due valori interi
     * 
     * Parametri:
     *   - (Integer n1, Integer n2): Coppia di valori interi
     * Restituisce: Integer (n1 mod n2)
     * Solleva: Fail se divisore è zero o se gli operandi non sono entrambi interi
     *)
    fun apply_mod (Syntax.Integer n1, Syntax.Integer 0) = 
          raise Fail ("Modulo per zero.\n" ^
                      "  Dividendo: " ^ Int.toString n1 ^ "\n" ^
                      "  Divisore:  0")
      | apply_mod (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Integer (n1 mod n2)
      | apply_mod (v1, v2) = 
          raise Fail ("L'operatore Mod richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* =========================================================================
     * OPERATORI DI CONFRONTO
     * ========================================================================= *)
    
    (* Applica operatore Eq (uguaglianza) su due valori
     * 
     * Scopo: Confronto di uguaglianza tra valori compatibili
     * 
     * Parametri:
     *   - (v1, v2): Coppia di valori (Integer, Boolean o Record)
     * Restituisce: Boolean (true se uguali, false altrimenti)
     * Solleva: Fail se i tipi sono incompatibili
     *)
    fun apply_eq (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Boolean (n1 = n2)
      | apply_eq (Syntax.Boolean b1, Syntax.Boolean b2) = Syntax.Boolean (b1 = b2)
      | apply_eq (Syntax.Record fields1, Syntax.Record fields2) = Syntax.Boolean (fields1 = fields2)
      | apply_eq (v1, v2) = 
          raise Fail ("L'operatore di uguaglianza richiede tipi compatibili.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* Applica operatore NEQ (disuguaglianza) su due valori
     * 
     * Scopo: Confronto di disuguaglianza tra valori compatibili
     * 
     * Parametri:
     *   - (v1, v2): Coppia di valori (Integer, Boolean o Record)
     * Restituisce: Boolean (true se diversi, false altrimenti)
     * Solleva: Fail se i tipi sono incompatibili
     *)
    fun apply_neq (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Boolean (n1 <> n2)
      | apply_neq (Syntax.Boolean b1, Syntax.Boolean b2) = Syntax.Boolean (b1 <> b2)
      | apply_neq (Syntax.Record fields1, Syntax.Record fields2) = Syntax.Boolean (fields1 <> fields2)
      | apply_neq (v1, v2) = 
          raise Fail ("L'operatore di disuguaglianza richiede tipi compatibili.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* Applica operatore LT (minore) su due interi
     * 
     * Scopo: Confronto "minore di" tra interi
     * 
     * Parametri:
     *   - (Integer n1, Integer n2): Coppia di valori interi
     * Restituisce: Boolean (n1 < n2)
     * Solleva: Fail se gli operandi non sono entrambi interi
     *)
    fun apply_lt (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Boolean (n1 < n2)
      | apply_lt (v1, v2) = 
          raise Fail ("L'operatore minore richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* Applica operatore LTEQ (minore o uguale) su due interi
     * 
     * Scopo: Confronto "minore o uguale a" tra interi
     * 
     * Parametri:
     *   - (Integer n1, Integer n2): Coppia di valori interi
     * Restituisce: Boolean (n1 <= n2)
     * Solleva: Fail se gli operandi non sono entrambi interi
     *)
    fun apply_lteq (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Boolean (n1 <= n2)
      | apply_lteq (v1, v2) = 
          raise Fail ("L'operatore minore o uguale richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* Applica operatore GT (maggiore) su due interi
     * 
     * Scopo: Confronto "maggiore di" tra interi
     * 
     * Parametri:
     *   - (Integer n1, Integer n2): Coppia di valori interi
     * Restituisce: Boolean (n1 > n2)
     * Solleva: Fail se gli operandi non sono entrambi interi
     *)
    fun apply_gt (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Boolean (n1 > n2)
      | apply_gt (v1, v2) = 
          raise Fail ("L'operatore maggiore richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* Applica operatore GTEQ (maggiore o uguale) su due interi
     * 
     * Scopo: Confronto "maggiore o uguale a" tra interi
     * 
     * Parametri:
     *   - (Integer n1, Integer n2): Coppia di valori interi
     * Restituisce: Boolean (n1 >= n2)
     * Solleva: Fail se gli operandi non sono entrambi interi
     *)
    fun apply_gteq (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Boolean (n1 >= n2)
      | apply_gteq (v1, v2) = 
          raise Fail ("L'operatore maggiore o uguale richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* =========================================================================
     * OPERATORI BOOLEANI
     * ========================================================================= *)
    
    (* Applica operatore And (congiunzione logica) su due booleani
     * 
     * Scopo: Congiunzione logica tra due valori booleani
     * 
     * Parametri:
     *   - (Boolean b1, Boolean b2): Coppia di valori booleani
     * Restituisce: Boolean (b1 andalso b2)
     * Solleva: Fail se gli operandi non sono entrambi booleani
     *)
    fun apply_and (Syntax.Boolean b1, Syntax.Boolean b2) = Syntax.Boolean (b1 andalso b2)
      | apply_and (v1, v2) = 
          raise Fail ("L'operatore And richiede due booleani.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* Applica operatore Or (disgiunzione logica) su due booleani
     * 
     * Scopo: Disgiunzione logica tra due valori booleani
     * 
     * Parametri:
     *   - (Boolean b1, Boolean b2): Coppia di valori booleani
     * Restituisce: Boolean (b1 orelse b2)
     * Solleva: Fail se gli operandi non sono entrambi booleani
     *)
    fun apply_or (Syntax.Boolean b1, Syntax.Boolean b2) = Syntax.Boolean (b1 orelse b2)
      | apply_or (v1, v2) = 
          raise Fail ("L'operatore Or richiede due booleani.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    (* Applica operatore Not (negazione logica) su un booleano
     * 
     * Scopo: Negazione logica di un valore booleano (operatore unario)
     * 
     * Parametri:
     *   - Boolean b: Valore booleano da negare
     * Restituisce: Boolean (not b)
     * Solleva: Fail se l'operando non è un booleano
     *)
    fun apply_not (Syntax.Boolean b) = Syntax.Boolean (not b)
      | apply_not v = 
          raise Fail ("L'operatore Not richiede un booleano.\n" ^
                      "  Operando: " ^ (PrintExpr.printexp v))
    
    (* =========================================================================
     * DISPATCHER CENTRALE
     * ========================================================================= *)
    
    (* Applica operatore binario tramite dispatch
     * 
     * Scopo: Funzione dispatcher centrale che inoltra gli operatori alle
     *        implementazioni specifiche
     * 
     * Parametri:
     *   - v1: Operando sinistro
     *   - oper: Operatore da applicare
     *   - v2: Operando destro
     * Restituisce: Risultato dell'operazione
     * Solleva: Fail se l'operatore non è applicabile ai valori dati
     * 
     * Comportamento:
     *   Inoltra ogni operatore alla sua funzione apply_* corrispondente
     *   mantenendo una singola entry point per tutte le operazioni binarie
     *)
    fun apply_operator (v1, Syntax.Plus, v2) = apply_plus (v1, v2)
      | apply_operator (v1, Syntax.Minus, v2) = apply_minus (v1, v2)
      | apply_operator (v1, Syntax.Times, v2) = apply_times (v1, v2)
      | apply_operator (v1, Syntax.Div, v2) = apply_div (v1, v2)
      | apply_operator (v1, Syntax.Mod, v2) = apply_mod (v1, v2)
      | apply_operator (v1, Syntax.Eq, v2) = apply_eq (v1, v2)
      | apply_operator (v1, Syntax.NEQ, v2) = apply_neq (v1, v2)
      | apply_operator (v1, Syntax.LT, v2) = apply_lt (v1, v2)
      | apply_operator (v1, Syntax.LTEQ, v2) = apply_lteq (v1, v2)
      | apply_operator (v1, Syntax.GT, v2) = apply_gt (v1, v2)
      | apply_operator (v1, Syntax.GTEQ, v2) = apply_gteq (v1, v2)
      | apply_operator (v1, Syntax.And, v2) = apply_and (v1, v2)
      | apply_operator (v1, Syntax.Or, v2) = apply_or (v1, v2)

end;
