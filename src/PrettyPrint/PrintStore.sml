load "Listsort";

structure PrintStore = struct
    
    fun pairToStrTyped NONE (l, v) = l ^ " = " ^ (Values.value_to_string v)
        | pairToStrTyped (SOME lookupType) (l, v) =
            let
                val typeOpt = lookupType l
            in
                l ^ " = " ^ (Values.value_to_string_typed typeOpt v)
            end

    fun pairToStr (l, v) = pairToStrTyped NONE (l, v)

    fun printstore_typed lookupType pairs =
        let
            val pairs' = Listsort.sort(fn ((l,_), (l', _)) => String.compare(l, l')) pairs
            fun join [] = ""
            | join [x] = pairToStrTyped lookupType x
            | join (x::xs) = pairToStrTyped lookupType x ^ ", " ^ join xs
        in
            case pairs' of
                [] => "{ }"
                | _  => "{ " ^ join pairs' ^ " }"
        end

    fun printstore pairs = printstore_typed NONE pairs

    fun printconf_typed lookupType (e,s) = "< " ^ (PrintExpr.printexp e) ^ " , " ^ (printstore_typed lookupType s) ^ ">";
    
    fun printconf(e,s) = printconf_typed NONE (e,s);
end;
