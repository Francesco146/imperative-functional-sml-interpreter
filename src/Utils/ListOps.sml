structure ListOps = struct
    
    fun list_mem x [] = false
        | list_mem x (h::t) = (h = x) orelse list_mem x t

    fun list_union l1 l2 =
            let
                    fun aux [] acc = acc
                        | aux (x::xs) acc = if list_mem x acc then aux xs acc else aux xs (x::acc)
            in aux l1 l2 end

    fun list_remove x [] = []
        | list_remove x (y::ys) = if x = y then list_remove x ys else y::(list_remove x ys);

end;
