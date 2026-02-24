structure Subtyping = struct
    
    fun subtype t1 t2 =
            
            let fun find_type [] lab = NONE
                    | find_type ((l,t)::rest) lab = if l = lab then SOME t else find_type rest lab
                    
                fun record_depth_width_covariant fields1 fields2 =
                    let fun check [] = true
                        | check ((l,t2)::rest) = (
                            case find_type fields1 l of
                                SOME t1 => (subtype t1 t2) andalso check rest
                                | NONE => false)
                    in check fields2 end
                fun rec_sub f1 f2 = record_depth_width_covariant f1 f2
                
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
