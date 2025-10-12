(* Utility di comparazione semantica *)

structure Comparison = struct
    (* Confronta i risultati di small-step e big-step (CBV) per una data espressione e store.
    Stampa i risultati e indica se coincidono o differiscono. Gestisce anche errori. *)
    fun comparaSemantiche (nome, exp, store) =
        let
            val _ = Colors.print_colored (Colors.bold ^ Colors.cyan) "\n━━━━━━━━━━ "; val _ = TextIO.print(nome); val _ = Colors.println_colored (Colors.bold ^ Colors.cyan) " ━━━━━━━━━━"
            
            (* Esegui evaluate ed eval una sola volta ciascuno e cattura risultato o errore *)
            val (smallValOpt, smallErr) =
                (case (SmallStep.evaluate(exp, store)) of
                    (r, st) => (SOME (r, st), NONE)
                ) handle Fail msg => (NONE, SOME msg)

            val (bigValOpt, bigErr) =
                (case (BigStepCBV.eval(exp, store)) of
                    (r, st) => (SOME (r, st), NONE)
                ) handle Fail msg => (NONE, SOME msg)

            (* Costruisci stringhe di output basate sugli outcome catturati *)
            val smallResult = (case smallValOpt of
                    SOME (r, st) => "Small-step: " ^ PrintExpr.printexp(r) ^ " con store " ^ PrintStore.printstore(st)
                | NONE => "Small-step: (errore)")

            val bigResult = (case bigValOpt of
                    SOME (r, st) => "Big-step: " ^ PrintExpr.printexp(r) ^ " con store " ^ PrintStore.printstore(st)
                | NONE => "Big-step: (errore)")

            (* Determina se i risultati coincidono: due successi con stesso valore+store, oppure
            due errori con lo stesso messaggio. In tutti gli altri casi sono differenti. *)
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

    (* Comparatori aggiuntivi per CBN: confronta small-step (esistente) con big-step CBN *)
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
