(* Controllo dei sottotipi *)

structure Subtyping = struct
    (* Sottotipi: riflessivo, transitivo, con regole per record e funzioni *)
    fun subtype t1 t2 =
            (* helper: controlla la lista dei campi dei record ignorando l'ordine convertendoli in una ricerca simile ad una mappa *)
            let fun find_type [] lab = NONE
                    | find_type ((l,t)::rest) lab = if l = lab then SOME t else find_type rest lab
                    (* Per la sottotipizzazione dei record seguiamo le regole width/depth/perm:
                        un tipo record R1 è sottotipo di R2 se R1 contiene almeno tutti i campi richiesti da R2
                        (regola di "width") e, per ogni campo richiesto, il tipo del campo in R1 è sottotipo del tipo
                        corrispondente in R2 (regola di "depth"). L'ordine delle etichette non è rilevante perché
                        confrontiamo i campi per etichetta (permutazione). In pratica: un record "più ricco"
                        (con più campi) è considerato sottotipo di uno "più povero" se soddisfa i campi richiesti.
                    *)
                fun record_depth_width_covariant fields1 fields2 =
                    let fun check [] = true
                        | check ((l,t2)::rest) = (
                            case find_type fields1 l of
                                SOME t1 => (subtype t1 t2) andalso check rest
                                | NONE => false)
                    in check fields2 end
                fun rec_sub f1 f2 = record_depth_width_covariant f1 f2
                (* uguaglianza strutturale per i tipi, tranne che utilizziamo il sottotipo in modo ricorsivo *)
                fun aux (Types.int, Types.int) = true
                    | aux (Types.bool, Types.bool) = true
                    | aux (Types.unit, Types.unit) = true
                    | aux (Types.Arrow(t1a, t1r), Types.Arrow(t2a, t2r)) = (subtype t2a t1a) andalso (subtype t1r t2r)
                    | aux (Types.RecordType f1, Types.RecordType f2) = rec_sub f1 f2
                    | aux (_, _) = false
            in
                if t1 = t2 then true
                else aux (t1, t2)
            end
end;
