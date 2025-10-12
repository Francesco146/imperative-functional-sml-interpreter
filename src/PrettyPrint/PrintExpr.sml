(* Utility di stampa delle espressioni *)

structure PrintExpr = struct
    (* Funzioni di pretty-printing *)
    fun printop Syntax.Plus = " + "
    |   printop Syntax.Minus = " - "
    |   printop Syntax.Times = " * "
    |   printop Syntax.Div = " / "
    |   printop Syntax.Mod = " % "
    |   printop Syntax.Eq = " = "
    |   printop Syntax.NEQ = " != "
    |   printop Syntax.LT = " < "
    |   printop Syntax.LTEQ = " <= "
    |   printop Syntax.GT = " > "
    |   printop Syntax.GTEQ = " >= "
    |   printop Syntax.And = " && "
    |   printop Syntax.Or = " || ";

    (* Converte espressioni in stringhe per la stampa *)
    fun printexp(Syntax.Integer n) = Int.toString n
    |   printexp(Syntax.Boolean b) = if b then "true" else "false"
    |   printexp(Syntax.Op(e1, opr, e2)) = "(" ^ (printexp e1) ^ (printop opr) ^ (printexp e2) ^ ")"
    |   printexp(Syntax.Not e) = "(not " ^ (printexp e) ^ ")"
    |   printexp(Syntax.If(e1, e2, e3)) = "if " ^ (printexp e1) ^ " then " ^ (printexp e2) ^ " else " ^ (printexp e3)
    |   printexp(Syntax.Deref l) = "!" ^ l
    |   printexp(Syntax.Assign(l, e)) = l ^ " := " ^ (printexp e)
    |   printexp(Syntax.Skip) = "skip"
    |   printexp(Syntax.Seq(e1, e2)) = (printexp(e1) ^ "; " ^ (printexp e2))
    |   printexp(Syntax.While(e1, e2)) = "while " ^ (printexp e1) ^ " do " ^ (printexp e2)
    |   printexp(Syntax.Choice(e1, e2)) = (printexp e1) ^ " ⊕ " ^ (printexp e2)
    |   printexp(Syntax.Parallel(e1, e2)) = (printexp e1) ^ " || " ^ (printexp e2)
    |   printexp(Syntax.Await(e1, e2)) = "await " ^ (printexp e1) ^ " protect " ^ (printexp e2) ^ " end"
    |   printexp(Syntax.Record fields) = let fun fld_print [] = ""
            | fld_print ((l,e)::[]) = l ^ " = " ^ (printexp e)
            | fld_print ((l,e)::rest) = l ^ " = " ^ (printexp e) ^ ", " ^ fld_print rest
        in
            "{ " ^ fld_print fields ^ " }"
        end
    |   printexp(Syntax.Var x) = x
    |   printexp(Syntax.Fn(x, t, e)) = "(fn " ^ x ^ " : " ^ (PrintType.printtype t) ^ " => " ^ (printexp e) ^ ")"
    |   printexp(Syntax.App(e1, e2)) = "(" ^ (printexp e1) ^ " " ^ (printexp e2) ^ ")"
    |   printexp(Syntax.AppCBN(e1, e2)) = "(CBN " ^ (printexp e1) ^ " " ^ (printexp e2) ^ ")"
    |   printexp(Syntax.Let(x, t, e1, e2)) = "let " ^ x ^ " : " ^ (PrintType.printtype t) ^ " = " ^ (printexp e1) ^ " in " ^ (printexp e2)
    |   printexp(Syntax.LetCBN(x, t, e1, e2)) = "letCBN " ^ x ^ " : " ^ (PrintType.printtype t) ^ " = " ^ (printexp e1) ^ " in " ^ (printexp e2)
    |   printexp(Syntax.Fix e) = "fix " ^ (printexp e)
    |   printexp(Syntax.FixV e) = "fixv " ^ (printexp e)
    |   printexp(Syntax.Rec (f, e)) = "rec " ^ f ^ "." ^ (printexp e)
    |   printexp(Syntax.RecV (f, e)) = "recv " ^ f ^ "." ^ (printexp e)
    |   printexp(Syntax.Proj(l, e)) = "#" ^ l ^ " " ^ (printexp e)
    |   printexp(Syntax.Cast(t, e)) = "(" ^ (PrintType.printtype t) ^ ")" ^ (printexp e);
end;
