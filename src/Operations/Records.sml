structure Records = struct

fun eval_fields (eval_fn : (Syntax.expr * 'store) -> (Syntax.expr * 'store)) 
                (fields : (string * Syntax.expr) list) 
                (store : 'store) : (Syntax.expr * 'store) =
    let
        
        fun eval_field_list [] s acc = (Syntax.Record (List.rev acc), s)
          | eval_field_list ((lbl, e)::rest) s acc =
            let
                val (v, s') = eval_fn (e, s)
            in
                eval_field_list rest s' ((lbl, v)::acc)
            end
    in
        eval_field_list fields store []
    end

fun find_field (lbl : string) (fields : (string * Syntax.expr) list) : Syntax.expr option =
    case List.find (fn (l, _) => l = lbl) fields of
        SOME (_, e) => SOME e
      | NONE => NONE

fun lookup_field (lbl : string) (fields : (string * Syntax.expr) list) : Syntax.expr =
    case find_field lbl fields of
        SOME e => e
      | NONE => 
        let
            val available_fields = String.concatWith ", " (List.map #1 fields)
            val error_msg = "Campo non trovato: '" ^ lbl ^ 
                          "' nel record con campi: {" ^ available_fields ^ "}"
        in
            raise Fail error_msg
        end

fun all_fields_values (fields : (string * Syntax.expr) list) : bool =
    List.all (fn (_, e) => Values.is_value e) fields

end 
