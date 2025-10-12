(* Utility di sostituzione delle variabili e alpha-conversion *)

structure Substitution = struct
    (* Calcola le variabili libere di un'espressione *)
    fun free_vars (Syntax.Integer _) = []
        | free_vars (Syntax.Boolean _) = []
        | free_vars Syntax.Skip = []
        | free_vars (Syntax.Fix e) = free_vars e
        | free_vars (Syntax.FixV e) = free_vars e
        | free_vars (Syntax.Rec (f, e)) = ListOps.list_remove f (free_vars e)
        | free_vars (Syntax.RecV (f, e)) = ListOps.list_remove f (free_vars e)
        | free_vars (Syntax.Var x) = [x]
        | free_vars (Syntax.Op (e1, _, e2)) = ListOps.list_union (free_vars e1) (free_vars e2)
        | free_vars (Syntax.Not e) = free_vars e
        | free_vars (Syntax.If (e1,e2,e3)) = ListOps.list_union (free_vars e1) (ListOps.list_union (free_vars e2) (free_vars e3))
        | free_vars (Syntax.Assign (_, e)) = free_vars e
        | free_vars (Syntax.Deref _) = []
        | free_vars (Syntax.Seq (e1, e2)) = ListOps.list_union (free_vars e1) (free_vars e2)
        | free_vars (Syntax.While (e1, e2)) = ListOps.list_union (free_vars e1) (free_vars e2)
        | free_vars (Syntax.Choice (e1, e2)) = ListOps.list_union (free_vars e1) (free_vars e2)
        | free_vars (Syntax.Parallel (e1, e2)) = ListOps.list_union (free_vars e1) (free_vars e2)
        | free_vars (Syntax.Await (e1, e2)) = ListOps.list_union (free_vars e1) (free_vars e2)
        | free_vars (Syntax.Record fields) = List.foldl (fn ((_,e), acc) => ListOps.list_union (free_vars e) acc) [] fields
        | free_vars (Syntax.Proj (_, e)) = free_vars e
        | free_vars (Syntax.Cast (_, e)) = free_vars e
        | free_vars (Syntax.Fn (x, _, e)) = ListOps.list_remove x (free_vars e)
        | free_vars (Syntax.App (e1, e2)) = ListOps.list_union (free_vars e1) (free_vars e2)
        | free_vars (Syntax.AppCBN (e1, e2)) = ListOps.list_union (free_vars e1) (free_vars e2)
        | free_vars (Syntax.Let (x, _, e1, e2)) = ListOps.list_union (free_vars e1) (ListOps.list_remove x (free_vars e2))
        | free_vars (Syntax.LetCBN (x, _, e1, e2)) = ListOps.list_union (free_vars e1) (ListOps.list_remove x (free_vars e2))

    (* Rinomina le occorrenze libere di "oldv" in "newv" evitando di entrare in scope che shadowano la variabile *)
    fun rename_free _ _ (Syntax.Integer n) = Syntax.Integer n
        | rename_free _ _ (Syntax.Boolean b) = Syntax.Boolean b
        | rename_free _ _ Syntax.Skip = Syntax.Skip
        | rename_free old new (Syntax.Var x) = if x = old then Syntax.Var new else Syntax.Var x
        | rename_free old new (Syntax.Op (e1, opr, e2)) = Syntax.Op (rename_free old new e1, opr, rename_free old new e2)
        | rename_free old new (Syntax.Not e) = Syntax.Not (rename_free old new e)
        | rename_free old new (Syntax.If (e1,e2,e3)) = Syntax.If (rename_free old new e1, rename_free old new e2, rename_free old new e3)
        | rename_free old new (Syntax.Assign (l, e)) = Syntax.Assign (l, rename_free old new e)
        | rename_free old new (Syntax.Deref l) = Syntax.Deref l
        | rename_free old new (Syntax.Seq (e1, e2)) = Syntax.Seq (rename_free old new e1, rename_free old new e2)
        | rename_free old new (Syntax.While (e1, e2)) = Syntax.While (rename_free old new e1, rename_free old new e2)
        | rename_free old new (Syntax.Choice (e1, e2)) = Syntax.Choice (rename_free old new e1, rename_free old new e2)
        | rename_free old new (Syntax.Parallel (e1, e2)) = Syntax.Parallel (rename_free old new e1, rename_free old new e2)
        | rename_free old new (Syntax.Await (e1, e2)) = Syntax.Await (rename_free old new e1, rename_free old new e2)
        | rename_free old new (Syntax.Record fields) = Syntax.Record (List.map (fn (l,e) => (l, rename_free old new e)) fields)
        | rename_free old new (Syntax.Proj (lab, e)) = Syntax.Proj (lab, rename_free old new e)
        | rename_free old new (Syntax.Cast (t, e)) = Syntax.Cast (t, rename_free old new e)
        | rename_free old new (Syntax.Fn (x, t, e)) = if x = old then Syntax.Fn (x, t, e) else Syntax.Fn (x, t, rename_free old new e)
        | rename_free old new (Syntax.App (e1, e2)) = Syntax.App (rename_free old new e1, rename_free old new e2)
        | rename_free old new (Syntax.AppCBN (e1, e2)) = Syntax.AppCBN (rename_free old new e1, rename_free old new e2)
        | rename_free old new (Syntax.Let (x, t, e1, e2)) = Syntax.Let (x, t, rename_free old new e1, if x = old then e2 else rename_free old new e2)
        | rename_free old new (Syntax.LetCBN (x, t, e1, e2)) = Syntax.LetCBN (x, t, rename_free old new e1, if x = old then e2 else rename_free old new e2)
        | rename_free old new (Syntax.Fix e) = Syntax.Fix (rename_free old new e)
        | rename_free old new (Syntax.FixV e) = Syntax.FixV (rename_free old new e)
        | rename_free old new (Syntax.Rec (f, e)) = if f = old then Syntax.Rec (f, e) else Syntax.Rec (f, rename_free old new e)
        | rename_free old new (Syntax.RecV (f, e)) = if f = old then Syntax.RecV (f, e) else Syntax.RecV (f, rename_free old new e)

    fun subst v x (Syntax.Integer n) = Syntax.Integer n (* Sostituzione di variabili: sostituisce x con v nell'espressione *)
        | subst v x (Syntax.Boolean b) = Syntax.Boolean b
        | subst v x (Syntax.Skip) = Syntax.Skip
        | subst v x (Syntax.Var y) = if x = y then v else Syntax.Var y (* Sostituisce solo se x corrisponde a y *)
        | subst v x (Syntax.Op (e1, opr, e2)) = Syntax.Op (subst v x e1, opr, subst v x e2) (* Sostituisce ricorsivamente in entrambi gli operandi *)
        | subst v x (Syntax.Not e) = Syntax.Not (subst v x e)
        | subst v x (Syntax.If (e1, e2, e3)) = Syntax.If (subst v x e1, subst v x e2, subst v x e3) (* Sostituisce ricorsivamente in condizione e rami *)
        | subst v x (Syntax.Assign (l, e)) = Syntax.Assign (l, subst v x e) (* Sostituisce solo nell'espressione assegnata *)
        | subst v x (Syntax.Deref l) = Syntax.Deref l
        | subst v x (Syntax.Seq (e1, e2)) = Syntax.Seq (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in entrambe le espressioni *)
        | subst v x (Syntax.While (e1, e2)) = Syntax.While (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in condizione e corpo *)
        | subst v x (Syntax.Choice (e1, e2)) = Syntax.Choice (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in entrambi i rami *)
        | subst v x (Syntax.Parallel (e1, e2)) = Syntax.Parallel (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in entrambi i processi *)
        | subst v x (Syntax.Await (e1, e2)) = Syntax.Await (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in condizione e blocco protetto *)
        | subst v x (Syntax.App (e1, e2)) = Syntax.App (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in funzione e argomento *)
        | subst v x (Syntax.AppCBN (e1, e2)) = Syntax.AppCBN (subst v x e1, subst v x e2) (* Sostituisce anche per CBN *)
        | subst v x (Syntax.Fix e) = Syntax.Fix (subst v x e)
        | subst v x (Syntax.FixV e) = Syntax.FixV (subst v x e)
        | subst v x (Syntax.Rec (y, e)) =
            if x = y then Syntax.Rec (y, e)
            else (
                if ListOps.list_mem y (free_vars v) then
                    let
                        val z = Fresh.fresh_name y
                        val e_ren = rename_free y z e
                    in Syntax.Rec (z, subst v x e_ren) end
                else Syntax.Rec (y, subst v x e)
            )
        | subst v x (Syntax.RecV (y, e)) =
            if x = y then Syntax.RecV (y, e)
            else (
                if ListOps.list_mem y (free_vars v) then
                    let
                        val z = Fresh.fresh_name y
                        val e_ren = rename_free y z e
                    in Syntax.RecV (z, subst v x e_ren) end
                else Syntax.RecV (y, subst v x e)
            )
        | subst v x (Syntax.Fn (y, t, e)) =
            if x = y then Syntax.Fn (y, t, e)   (* x è legato, nessuna sostituzione *)
            else (
                (* Se il binder y appare nelle variabili libere di v, facciamo alpha-conversion per evitare capture *)
                if ListOps.list_mem y (free_vars v) then
                    let
                        val z = Fresh.fresh_name y
                        val e_ren = rename_free y z e
                    in Syntax.Fn (z, t, subst v x e_ren) end
                else Syntax.Fn (y, t, subst v x e)
            )
        | subst v x (Syntax.Let (y, t, e1, e2)) =
            if x = y then Syntax.Let (y, t, subst v x e1, e2)  (* x è riassegnato in e2 *)
            else (
                if ListOps.list_mem y (free_vars v) then
                    let
                        val z = Fresh.fresh_name y
                        val e2_ren = rename_free y z e2
                    in Syntax.Let (z, t, subst v x e1, subst v x e2_ren) end
                else Syntax.Let (y, t, subst v x e1, subst v x e2)
            )
        | subst v x (Syntax.LetCBN (y, t, e1, e2)) =
            if x = y then Syntax.LetCBN (y, t, subst v x e1, e2)  (* x è riassegnato in e2 *)
            else (
                if ListOps.list_mem y (free_vars v) then
                    let
                        val z = Fresh.fresh_name y
                        val e2_ren = rename_free y z e2
                    in Syntax.LetCBN (z, t, subst v x e1, subst v x e2_ren) end
                else Syntax.LetCBN (y, t, subst v x e1, subst v x e2)
            )
        | subst v x (Syntax.Record fields) = Syntax.Record (List.map (fn (lab, e) => (lab, subst v x e)) fields)
        | subst v x (Syntax.Proj (lab, e)) = Syntax.Proj (lab, subst v x e)
        | subst v x (Syntax.Cast (t, e)) = Syntax.Cast (t, subst v x e)
end;
