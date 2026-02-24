structure Fixpoint = struct
    
    fun create_fixpoint_wrapper fix_expr param_type =
        let 
            val z = Fresh.fresh_name "_x"
        in 
            Syntax.Fn (z, param_type, Syntax.App (fix_expr, Syntax.Var z))
        end

    fun extract_wrapper_param_type (Syntax.Fn (_, inner_param_type, _)) _ = inner_param_type
    | extract_wrapper_param_type _ fallback_type = fallback_type
end
