structure Comparison = struct
    
    fun comparaSemantiche (nome, exp, store) =
        let
            val _ = Colors.print_colored (Colors.bold ^ Colors.cyan) "\n━━━━━━━━━━ "; val _ = TextIO.print(nome); val _ = Colors.println_colored (Colors.bold ^ Colors.cyan) " ━━━━━━━━━━"
            
            val (smallValOpt, smallErr) =
                (case (SmallStep.evaluate(exp, store)) of
                    (r, st) => (SOME (r, st), NONE)
                ) handle Fail msg => (NONE, SOME msg)

            val (bigValOpt, bigErr) =
                (case (BigStepCBV.eval(exp, store)) of
                    (r, st) => (SOME (r, st), NONE)
                ) handle Fail msg => (NONE, SOME msg)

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

            val smallResult = (case smallValOpt of
                    SOME (r, st) => "Small-step: " ^ PrintExpr.printexp(r) ^ " con store " ^ PrintStore.printstore_typed (SOME (makeLookupType st)) st
                | NONE => "Small-step: (errore)")

            val bigResult = (case bigValOpt of
                    SOME (r, st) => "Big-step: " ^ PrintExpr.printexp(r) ^ " con store " ^ PrintStore.printstore_typed (SOME (makeLookupType st)) st
                | NONE => "Big-step: (errore)")

            val same = (case (smallValOpt, bigValOpt, smallErr, bigErr) of
                    (SOME (r1, s1), SOME (r2, s2), NONE, NONE) => (PrintExpr.printexp r1 = PrintExpr.printexp r2) andalso (PrintStore.printstore s1 = PrintStore.printstore s2)
                | (NONE, NONE, SOME m1, SOME m2) => (m1 = m2)
                | _ => false)

            val comparison = if same then Colors.colored Colors.bright_green "✓ I risultati coincidono!" else Colors.colored Colors.bright_yellow "⚡ I risultati differiscono!"
        in (
            Colors.print_colored Colors.dim (smallResult ^ "\n");
            (case smallErr of NONE => () | SOME m => Colors.println_colored Colors.red ("  ❌ Errore small-step: " ^ m));
            Colors.print_colored Colors.dim (bigResult ^ "\n");
            (case bigErr of NONE => () | SOME m => Colors.println_colored Colors.red ("  ❌ Errore big-step: " ^ m));
            TextIO.print(comparison ^ "\n")
        )
        end;

    fun comparaSemanticheCBN (nome, exp, store) =
        let
            val _ = Colors.print_colored (Colors.bold ^ Colors.cyan) "\n━━━━━━━━━━ "; val _ = TextIO.print(nome ^ " (CBN)"); val _ = Colors.println_colored (Colors.bold ^ Colors.cyan) " ━━━━━━━━━━"
            val (smallValOpt, smallErr) = (case (SmallStep.evaluate(exp, store)) of (r, st) => (SOME (r, st), NONE)) handle Fail msg => (NONE, SOME msg)
            val (cbnValOpt, cbnErr) = (case (BigStepCBN.eval_cbn(exp, store)) of (r, st) => (SOME (r, st), NONE)) handle Fail msg => (NONE, SOME msg)
            val smallResult = (case smallValOpt of SOME (r, st) => "Small-step(CBV): " ^ PrintExpr.printexp(r) ^ " con store " ^ PrintStore.printstore(st) | NONE => "Small-step(CBV): (errore)")
            val cbnResult = (case cbnValOpt of SOME (r, st) => "Big-step(CBN): " ^ PrintExpr.printexp(r) ^ " con store " ^ PrintStore.printstore(st) | NONE => "Big-step(CBN): (errore)")
            val same = (case (smallValOpt, cbnValOpt, smallErr, cbnErr) of (SOME (r1, s1), SOME (r2, s2), NONE, NONE) => (PrintExpr.printexp r1 = PrintExpr.printexp r2) andalso (PrintStore.printstore s1 = PrintStore.printstore s2) | (NONE, NONE, SOME m1, SOME m2) => (m1 = m2) | _ => false)
            val comparison = if same then Colors.colored Colors.bright_green "✓ I risultati coincidono (CBV vs CBN)!" else Colors.colored Colors.bright_yellow "⚡ I risultati differiscono (CBV vs CBN)!"
        in
            (Colors.print_colored Colors.dim (smallResult ^ "\n"); (case smallErr of NONE => () | SOME m => Colors.println_colored Colors.red ("  ❌ Errore small-step: " ^ m)); Colors.print_colored Colors.dim (cbnResult ^ "\n"); (case cbnErr of NONE => () | SOME m => Colors.println_colored Colors.red ("  ❌ Errore CBN: " ^ m)); TextIO.print(comparison ^ "\n"))
        end;
end;
