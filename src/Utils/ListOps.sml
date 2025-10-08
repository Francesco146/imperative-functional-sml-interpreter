(* Funzioni per le liste *)

structure ListOps = struct
    (* Verifica se un elemento è presente in una lista *)
    fun list_mem x [] = false
        | list_mem x (h::t) = (h = x) orelse list_mem x t

    (* union semplice che preserva elementi senza duplicati *)
    fun list_union l1 l2 =
            let
                    fun aux [] acc = acc
                        | aux (x::xs) acc = if list_mem x acc then aux xs acc else aux xs (x::acc)
            in aux l1 l2 end

    fun list_remove x [] = []
        | list_remove x (y::ys) = if x = y then list_remove x ys else y::(list_remove x ys);

end;
