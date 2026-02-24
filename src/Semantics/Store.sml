structure Store = struct
    
    fun lookup ( [], l ) = NONE
        | lookup ( (l',v')::pairs, l) =
            if l = l' then
                SOME v'
            else
                lookup (pairs,l)

    fun update' front [] (l,v) = NONE
        | update' front ((l',v')::pairs) (l,v) =
            if l = l' then
                SOME(front @ ((l,v)::pairs) )
            else
                update' ((l',v')::front) pairs (l,v)

    fun update (s, (l,v)) = update' [] s (l,v)
end;
