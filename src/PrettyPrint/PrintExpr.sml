(* Utility di stampa delle espressioni *)

structure PrintExpr = struct
    (* Funzioni di pretty-printing *)
    fun printop Plus = " + "
    |   printop Minus = " - "
    |   printop Times = " * "
    |   printop Div = " / "
    |   printop Mod = " % "
    |   printop Eq = " = "
    |   printop NEQ = " != "
    |   printop LT = " < "
    |   printop LTEQ = " <= "
    |   printop GT = " > "
    |   printop GTEQ = " >= "
    |   printop And = " && "
    |   printop Or = " || ";

    (* Converte espressioni in stringhe per la stampa *)
    fun printexp(Integer n) = makestring n
    |   printexp(Boolean b) = if b then "true" else "false"
    |   printexp(Op(e1, opr, e2)) = "(" ^ (printexp e1) ^ (printop opr) ^ (printexp e2) ^ ")"
    |   printexp(Not e) = "(not " ^ (printexp e) ^ ")"
    |   printexp(If(e1, e2, e3)) = "if " ^ (printexp e1) ^ " then " ^ (printexp e2) ^ " else " ^ (printexp e3)
    |   printexp(Deref l) = "!" ^ l
    |   printexp(Assign(l, e)) = l ^ " := " ^ (printexp e)
    |   printexp(Skip) = "skip"
    |   printexp(Seq(e1, e2)) = (printexp(e1) ^ "; " ^ (printexp e2))
    |   printexp(While(e1, e2)) = "while " ^ (printexp e1) ^ " do " ^ (printexp e2)
    |   printexp(Choice(e1, e2)) = (printexp e1) ^ " ⊕ " ^ (printexp e2)
    |   printexp(Parallel(e1, e2)) = (printexp e1) ^ " || " ^ (printexp e2)
    |   printexp(Await(e1, e2)) = "await " ^ (printexp e1) ^ " protect " ^ (printexp e2) ^ " end"
    |   printexp(Record fields) = let fun fld_print [] = ""
            | fld_print ((l,e)::[]) = l ^ " = " ^ (printexp e)
            | fld_print ((l,e)::rest) = l ^ " = " ^ (printexp e) ^ ", " ^ fld_print rest
        in
            "{ " ^ fld_print fields ^ " }"
        end
    |   printexp(Var x) = x
    |   printexp(Fn(x, t, e)) = "(fn " ^ x ^ " : " ^ (printtype t) ^ " => " ^ (printexp e) ^ ")"
    |   printexp(App(e1, e2)) = "(" ^ (printexp e1) ^ " " ^ (printexp e2) ^ ")"
    |   printexp(AppCBN(e1, e2)) = "(CBN " ^ (printexp e1) ^ " " ^ (printexp e2) ^ ")"
    |   printexp(Let(x, t, e1, e2)) = "let " ^ x ^ " : " ^ (printtype t) ^ " = " ^ (printexp e1) ^ " in " ^ (printexp e2)
    |   printexp(LetCBN(x, t, e1, e2)) = "letCBN " ^ x ^ " : " ^ (printtype t) ^ " = " ^ (printexp e1) ^ " in " ^ (printexp e2)
    |   printexp(Fix e) = "fix " ^ (printexp e)
    |   printexp(FixV e) = "fixv " ^ (printexp e)
    |   printexp(Rec (f, e)) = "rec " ^ f ^ "." ^ (printexp e)
    |   printexp(RecV (f, e)) = "recv " ^ f ^ "." ^ (printexp e)
    |   printexp(Proj(l, e)) = "#" ^ l ^ " " ^ (printexp e)
    |   printexp(Cast(t, e)) = "(" ^ (printtype t) ^ ")" ^ (printexp e);
end;
