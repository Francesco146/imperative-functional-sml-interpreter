(* Operazioni sullo Store (lookup, update) *)

structure Store = struct
    (* Cerca una locazione nello store, restituendo NONE se non trovata *)
    fun lookup ( [], l ) = NONE
        | lookup ( (l',n')::pairs, l) =
        (* Se l è la loc cercata ret il val, altrimenti procedo ricorsivamente *)
            if l = l' then
                SOME n'
            else
                lookup (pairs,l)

    (* Funzione ausiliaria per update: costruisce un nuovo store accumulando gli elementi front *)
    fun update' front [] (l,n) = NONE
        | update' front ((l',n')::pairs) (l,n) =
            if l = l' then
                SOME(front @ ((l,n)::pairs) )  (* Trovata la locazione, aggiorna il suo valore appendendo il nuovo valore *)
            else
                update' ((l',n')::front) pairs (l,n)  (* Continua la ricerca *)

    (* Aggiorna una locazione nello store con un nuovo valore *)
    fun update (s, (l,n)) = update' [] s (l,n)
end;
