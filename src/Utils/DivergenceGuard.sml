structure DivergenceGuard = struct
    
    val max_smallstep_iterations = ref 1000
    
    val max_bigstep_cbv_iterations = ref 1000
    
    val max_bigstep_cbn_iterations = ref 1000
    
    fun set_smallstep_max n = max_smallstep_iterations := n
    
    fun set_bigstep_cbv_max n = max_bigstep_cbv_iterations := n
    
    fun set_bigstep_cbn_max n = max_bigstep_cbn_iterations := n
    
    fun set_all_max n = (
        max_smallstep_iterations := n;
        max_bigstep_cbv_iterations := n;
        max_bigstep_cbn_iterations := n
    )
    
    fun check_iteration_limit (count, semantic_name, max_value, expr) =
        if count <= 0 then
            raise Fail ("Runtime: superato il numero massimo di iterazioni (" ^ 
                       Int.toString max_value ^ 
                       ") in " ^ semantic_name ^ 
                       " (possibile divergenza). Espressione sospetta: " ^ 
                       PrintExpr.printexp expr)
        else ()
    
    fun get_smallstep_max () = !max_smallstep_iterations
    
    fun get_bigstep_cbv_max () = !max_bigstep_cbv_iterations
    
    fun get_bigstep_cbn_max () = !max_bigstep_cbn_iterations
    
end;
