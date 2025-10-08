(* Utility di comparazione semantica *)

structure Comparison = struct
    (* Confronta i risultati di small-step e big-step (CBV) per una data espressione e store.
    Stampa i risultati e indica se coincidono o differiscono. Gestisce anche errori. *)
    fun comparaSemantiche (nome, exp, store) =
        let
            val _ = print_colored (bold ^ cyan) "\n━━━━━━━━━━ "; val _ = TextIO.print(nome); val _ = println_colored (bold ^ cyan) " ━━━━━━━━━━"
            
            (* Esegui evaluate ed eval una sola volta ciascuno e cattura risultato o errore *)
            val (smallValOpt, smallErr) =
                (case (evaluate(exp, store)) of
                    (r, st) => (SOME (r, st), NONE)
                ) handle Fail msg => (NONE, SOME msg)

            val (bigValOpt, bigErr) =
                (case (eval(exp, store)) of
                    (r, st) => (SOME (r, st), NONE)
                ) handle Fail msg => (NONE, SOME msg)

            (* Costruisci stringhe di output basate sugli outcome catturati *)
            val smallResult = (case smallValOpt of
                    SOME (r, st) => "Small-step: " ^ printexp(r) ^ " con store " ^ printstore(st)
                | NONE => "Small-step: (errore)")

            val bigResult = (case bigValOpt of
                    SOME (r, st) => "Big-step: " ^ printexp(r) ^ " con store " ^ printstore(st)
                | NONE => "Big-step: (errore)")

            (* Determina se i risultati coincidono: due successi con stesso valore+store, oppure
            due errori con lo stesso messaggio. In tutti gli altri casi sono differenti. *)
            val same = (case (smallValOpt, bigValOpt, smallErr, bigErr) of
                    (SOME (r1, s1), SOME (r2, s2), NONE, NONE) => (printexp r1 = printexp r2) andalso (printstore s1 = printstore s2)
                | (NONE, NONE, SOME m1, SOME m2) => (m1 = m2)
                | _ => false)

            val comparison = if same then colored bright_green "✓ I risultati coincidono!" else colored bright_yellow "⚡ I risultati differiscono!"
        in (
            print_colored dim (smallResult ^ "\n");
            (case smallErr of NONE => () | SOME m => println_colored red ("  ❌ Errore small-step: " ^ m));
            print_colored dim (bigResult ^ "\n");
            (case bigErr of NONE => () | SOME m => println_colored red ("  ❌ Errore big-step: " ^ m));
            TextIO.print(comparison ^ "\n")
        )
        end;

    (* Comparatori aggiuntivi per CBN: confronta small-step (esistente) con big-step CBN *)
    fun comparaSemanticheCBN (nome, exp, store) =
        let
            val _ = print_colored (bold ^ cyan) "\n━━━━━━━━━━ "; val _ = TextIO.print(nome ^ " (CBN)"); val _ = println_colored (bold ^ cyan) " ━━━━━━━━━━"
            val (smallValOpt, smallErr) = (case (evaluate(exp, store)) of (r, st) => (SOME (r, st), NONE)) handle Fail msg => (NONE, SOME msg)
            val (cbnValOpt, cbnErr) = (case (eval_cbn(exp, store)) of (r, st) => (SOME (r, st), NONE)) handle Fail msg => (NONE, SOME msg)
            val smallResult = (case smallValOpt of SOME (r, st) => "Small-step(CBV): " ^ printexp(r) ^ " con store " ^ printstore(st) | NONE => "Small-step(CBV): (errore)")
            val cbnResult = (case cbnValOpt of SOME (r, st) => "Big-step(CBN): " ^ printexp(r) ^ " con store " ^ printstore(st) | NONE => "Big-step(CBN): (errore)")
            val same = (case (smallValOpt, cbnValOpt, smallErr, cbnErr) of (SOME (r1, s1), SOME (r2, s2), NONE, NONE) => (printexp r1 = printexp r2) andalso (printstore s1 = printstore s2) | (NONE, NONE, SOME m1, SOME m2) => (m1 = m2) | _ => false)
            val comparison = if same then colored bright_green "✓ I risultati coincidono (CBV vs CBN)!" else colored bright_yellow "⚡ I risultati differiscono (CBV vs CBN)!"
        in
            (print_colored dim (smallResult ^ "\n"); (case smallErr of NONE => () | SOME m => println_colored red ("  ❌ Errore small-step: " ^ m)); print_colored dim (cbnResult ^ "\n"); (case cbnErr of NONE => () | SOME m => println_colored red ("  ❌ Errore CBN: " ^ m)); TextIO.print(comparison ^ "\n"))
        end;
end;
