(* Driver principale per la valutazione con stampa formattata *)

structure Evaluator = struct
    (* Stampa ricorsivamente i passi di riduzione *)
    fun printreduce'(e,s) =
        ( (case SmallStep.reduce(e,s) of
            SOME(e', s') => (Colors.print_colored Colors.dim ("\n --> " ^ PrintStore.printconf(e', s')); printreduce'(e', s'))
            | NONE => (Colors.print_colored Colors.green "\n -/-> ";
                if Values.is_value e then Colors.print_colored Colors.green "(un valore)\n"
                else Colors.print_colored Colors.yellow "(bloccato - non è un valore)") )
            handle Fail msg => (Colors.println_colored Colors.red ("\n ❌ Errore: " ^ msg))
        );

    (* Stampa tutti i passi di riduzione di un'espressione *)
    fun printreduce(e,s) = (
        Colors.print_colored (Colors.bold ^ Colors.white) ("     " ^ (PrintStore.printconf(e,s)));
        printreduce'(e,s)
    );
end;
