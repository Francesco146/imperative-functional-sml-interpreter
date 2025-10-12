(* Utility di stampa dello Store *)

load "Listsort";

structure PrintStore = struct
    (* Funzione ausiliaria per trasformare una coppia in stringa *)
    fun pairToStr (l,n) = l ^ " = " ^ Int.toString n

    (* Stampa lo store, ordinando le locazioni alfabeticamente *)
    fun printstore pairs =
        let
            val pairs' = Listsort.sort(fn ((l,n), (l', n')) => String.compare(l, l')) pairs
            fun join [] = ""
            | join [x] = pairToStr x
            | join (x::xs) = pairToStr x ^ ", " ^ join xs
        in
            case pairs' of
                [] => "{ }"
                | _  => "{ " ^ join pairs' ^ " }"
        end;

    (* Stampa configurazione (espressione e store) *)
    fun printconf(e,s) = "< " ^ (PrintExpr.printexp e) ^ " , " ^ (printstore s) ^ ">";
end;
