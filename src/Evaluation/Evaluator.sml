structure Evaluator = struct
    
    fun makeLookupType st =
        let
            val locGamma = List.mapPartial 
                (fn (l, v) => 
                    case TypeChecker.infertype' [] [] v of
                        SOME t => SOME (l, Types.Ref t)
                        | NONE => NONE
                ) st
        in
            fn loc => 
                (case Store.lookup (locGamma, loc) of
                    SOME (Types.Ref t) => SOME t
                    | _ => NONE)
        end
    
    fun printreduce'(e,s) =
        ( (case SmallStep.reduce(e,s) of
            SOME(e', s') => 
                let val lookupType = makeLookupType s'
                in (Colors.print_colored Colors.dim ("\n --> " ^ PrintStore.printconf_typed (SOME lookupType) (e', s')); printreduce'(e', s'))
                end
            | NONE => (Colors.print_colored Colors.green "\n -/-> ";
                if Values.is_value e then Colors.print_colored Colors.green "(un valore)\n"
                else Colors.print_colored Colors.yellow "(bloccato - non è un valore)") )
            handle Fail msg => (Colors.println_colored Colors.red ("\n ❌ Errore: " ^ msg))
        );

    fun printreduce(e,s) = 
        let val lookupType = makeLookupType s
        in (
            Colors.print_colored (Colors.bold ^ Colors.white) ("     " ^ (PrintStore.printconf_typed (SOME lookupType) (e,s)));
            printreduce'(e,s)
        )
        end;
end;
