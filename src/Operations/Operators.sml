structure Operators = struct
    
    fun apply_plus (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Integer (n1 + n2)
      | apply_plus (v1, v2) = 
          raise Fail ("L'operatore Plus richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_minus (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Integer (n1 - n2)
      | apply_minus (v1, v2) = 
          raise Fail ("L'operatore Minus richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_times (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Integer (n1 * n2)
      | apply_times (v1, v2) = 
          raise Fail ("L'operatore Times richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_div (Syntax.Integer n1, Syntax.Integer 0) = 
          raise Fail ("Divisione per zero.\n" ^
                      "  Dividendo: " ^ Int.toString n1 ^ "\n" ^
                      "  Divisore:  0")
      | apply_div (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Integer (n1 div n2)
      | apply_div (v1, v2) = 
          raise Fail ("L'operatore Div richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_mod (Syntax.Integer n1, Syntax.Integer 0) = 
          raise Fail ("Modulo per zero.\n" ^
                      "  Dividendo: " ^ Int.toString n1 ^ "\n" ^
                      "  Divisore:  0")
      | apply_mod (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Integer (n1 mod n2)
      | apply_mod (v1, v2) = 
          raise Fail ("L'operatore Mod richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_eq (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Boolean (n1 = n2)
      | apply_eq (Syntax.Boolean b1, Syntax.Boolean b2) = Syntax.Boolean (b1 = b2)
      | apply_eq (Syntax.Record fields1, Syntax.Record fields2) = Syntax.Boolean (fields1 = fields2)
      | apply_eq (v1, v2) = 
          raise Fail ("L'operatore di uguaglianza richiede tipi compatibili.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_neq (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Boolean (n1 <> n2)
      | apply_neq (Syntax.Boolean b1, Syntax.Boolean b2) = Syntax.Boolean (b1 <> b2)
      | apply_neq (Syntax.Record fields1, Syntax.Record fields2) = Syntax.Boolean (fields1 <> fields2)
      | apply_neq (v1, v2) = 
          raise Fail ("L'operatore di disuguaglianza richiede tipi compatibili.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_lt (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Boolean (n1 < n2)
      | apply_lt (v1, v2) = 
          raise Fail ("L'operatore minore richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_lteq (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Boolean (n1 <= n2)
      | apply_lteq (v1, v2) = 
          raise Fail ("L'operatore minore o uguale richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_gt (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Boolean (n1 > n2)
      | apply_gt (v1, v2) = 
          raise Fail ("L'operatore maggiore richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_gteq (Syntax.Integer n1, Syntax.Integer n2) = Syntax.Boolean (n1 >= n2)
      | apply_gteq (v1, v2) = 
          raise Fail ("L'operatore maggiore o uguale richiede due interi.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_and (Syntax.Boolean b1, Syntax.Boolean b2) = Syntax.Boolean (b1 andalso b2)
      | apply_and (v1, v2) = 
          raise Fail ("L'operatore And richiede due booleani.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_or (Syntax.Boolean b1, Syntax.Boolean b2) = Syntax.Boolean (b1 orelse b2)
      | apply_or (v1, v2) = 
          raise Fail ("L'operatore Or richiede due booleani.\n" ^
                      "  Operando sinistro:  " ^ (PrintExpr.printexp v1) ^ "\n" ^
                      "  Operando destro: " ^ (PrintExpr.printexp v2))
    
    fun apply_not (Syntax.Boolean b) = Syntax.Boolean (not b)
      | apply_not v = 
          raise Fail ("L'operatore Not richiede un booleano.\n" ^
                      "  Operando: " ^ (PrintExpr.printexp v))
    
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
