(* Driver principale per la valutazione con stampa formattata *)

structure Evaluator = struct
    (* Stampa ricorsivamente i passi di riduzione *)
    fun printreduce'(e,s) =
        ( (case reduce(e,s) of
            SOME(e', s') => (print_colored dim ("\n --> " ^ printconf(e', s')); printreduce'(e', s'))
            | NONE => (print_colored green "\n -/-> ";
                if is_value e then print_colored green "(un valore)\n"
                else print_colored yellow "(bloccato - non è un valore)") )
            handle Fail msg => (println_colored red ("\n ❌ Errore: " ^ msg))
        );

    (* Stampa tutti i passi di riduzione di un'espressione *)
    fun printreduce(e,s) = (
        print_colored (bold ^ white) ("     " ^ (printconf(e,s)));
        printreduce'(e,s)
    );
end;
