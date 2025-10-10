(* Utility di sostituzione delle variabili e alpha-conversion *)

structure Substitution = struct
    (* Calcola le variabili libere di un'espressione *)
    fun free_vars (Integer _) = []
        | free_vars (Boolean _) = []
        | free_vars Skip = []
        | free_vars (Fix e) = free_vars e
        | free_vars (FixV e) = free_vars e
        | free_vars (Rec (f, e)) = list_remove f (free_vars e)
        | free_vars (RecV (f, e)) = list_remove f (free_vars e)
        | free_vars (Var x) = [x]
        | free_vars (Op (e1, _, e2)) = list_union (free_vars e1) (free_vars e2)
        | free_vars (Not e) = free_vars e
        | free_vars (If (e1,e2,e3)) = list_union (free_vars e1) (list_union (free_vars e2) (free_vars e3))
        | free_vars (Assign (_, e)) = free_vars e
        | free_vars (Deref _) = []
        | free_vars (Seq (e1, e2)) = list_union (free_vars e1) (free_vars e2)
        | free_vars (While (e1, e2)) = list_union (free_vars e1) (free_vars e2)
        | free_vars (Choice (e1, e2)) = list_union (free_vars e1) (free_vars e2)
        | free_vars (Parallel (e1, e2)) = list_union (free_vars e1) (free_vars e2)
        | free_vars (Await (e1, e2)) = list_union (free_vars e1) (free_vars e2)
        | free_vars (Record fields) = List.foldl (fn ((_,e), acc) => list_union (free_vars e) acc) [] fields
        | free_vars (Proj (_, e)) = free_vars e
        | free_vars (Cast (_, e)) = free_vars e
        | free_vars (Fn (x, _, e)) = list_remove x (free_vars e)
        | free_vars (App (e1, e2)) = list_union (free_vars e1) (free_vars e2)
        | free_vars (AppCBN (e1, e2)) = list_union (free_vars e1) (free_vars e2)
        | free_vars (Let (x, _, e1, e2)) = list_union (free_vars e1) (list_remove x (free_vars e2))
        | free_vars (LetCBN (x, _, e1, e2)) = list_union (free_vars e1) (list_remove x (free_vars e2))

    (* Rinomina le occorrenze libere di "oldv" in "newv" evitando di entrare in scope che shadowano la variabile *)
    fun rename_free _ _ (Integer n) = Integer n
        | rename_free _ _ (Boolean b) = Boolean b
        | rename_free _ _ Skip = Skip
        | rename_free old new (Var x) = if x = old then Var new else Var x
        | rename_free old new (Op (e1, opr, e2)) = Op (rename_free old new e1, opr, rename_free old new e2)
        | rename_free old new (Not e) = Not (rename_free old new e)
        | rename_free old new (If (e1,e2,e3)) = If (rename_free old new e1, rename_free old new e2, rename_free old new e3)
        | rename_free old new (Assign (l, e)) = Assign (l, rename_free old new e)
        | rename_free old new (Deref l) = Deref l
        | rename_free old new (Seq (e1, e2)) = Seq (rename_free old new e1, rename_free old new e2)
        | rename_free old new (While (e1, e2)) = While (rename_free old new e1, rename_free old new e2)
        | rename_free old new (Choice (e1, e2)) = Choice (rename_free old new e1, rename_free old new e2)
        | rename_free old new (Parallel (e1, e2)) = Parallel (rename_free old new e1, rename_free old new e2)
        | rename_free old new (Await (e1, e2)) = Await (rename_free old new e1, rename_free old new e2)
        | rename_free old new (Record fields) = Record (List.map (fn (l,e) => (l, rename_free old new e)) fields)
        | rename_free old new (Proj (lab, e)) = Proj (lab, rename_free old new e)
        | rename_free old new (Cast (t, e)) = Cast (t, rename_free old new e)
        | rename_free old new (Fn (x, t, e)) = if x = old then Fn (x, t, e) else Fn (x, t, rename_free old new e)
        | rename_free old new (App (e1, e2)) = App (rename_free old new e1, rename_free old new e2)
        | rename_free old new (AppCBN (e1, e2)) = AppCBN (rename_free old new e1, rename_free old new e2)
        | rename_free old new (Let (x, t, e1, e2)) = Let (x, t, rename_free old new e1, if x = old then e2 else rename_free old new e2)
        | rename_free old new (LetCBN (x, t, e1, e2)) = LetCBN (x, t, rename_free old new e1, if x = old then e2 else rename_free old new e2)
        | rename_free old new (Fix e) = Fix (rename_free old new e)
        | rename_free old new (FixV e) = FixV (rename_free old new e)
        | rename_free old new (Rec (f, e)) = if f = old then Rec (f, e) else Rec (f, rename_free old new e)
        | rename_free old new (RecV (f, e)) = if f = old then RecV (f, e) else RecV (f, rename_free old new e)

    fun subst v x (Integer n) = Integer n (* Sostituzione di variabili: sostituisce x con v nell'espressione *)
        | subst v x (Boolean b) = Boolean b
        | subst v x (Skip) = Skip
        | subst v x (Var y) = if x = y then v else Var y (* Sostituisce solo se x corrisponde a y *)
        | subst v x (Op (e1, opr, e2)) = Op (subst v x e1, opr, subst v x e2) (* Sostituisce ricorsivamente in entrambi gli operandi *)
        | subst v x (Not e) = Not (subst v x e)
        | subst v x (If (e1, e2, e3)) = If (subst v x e1, subst v x e2, subst v x e3) (* Sostituisce ricorsivamente in condizione e rami *)
        | subst v x (Assign (l, e)) = Assign (l, subst v x e) (* Sostituisce solo nell'espressione assegnata *)
        | subst v x (Deref l) = Deref l
        | subst v x (Seq (e1, e2)) = Seq (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in entrambe le espressioni *)
        | subst v x (While (e1, e2)) = While (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in condizione e corpo *)
        | subst v x (Choice (e1, e2)) = Choice (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in entrambi i rami *)
        | subst v x (Parallel (e1, e2)) = Parallel (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in entrambi i processi *)
        | subst v x (Await (e1, e2)) = Await (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in condizione e blocco protetto *)
        | subst v x (App (e1, e2)) = App (subst v x e1, subst v x e2) (* Sostituisce ricorsivamente in funzione e argomento *)
        | subst v x (AppCBN (e1, e2)) = AppCBN (subst v x e1, subst v x e2) (* Sostituisce anche per CBN *)
        | subst v x (Fix e) = Fix (subst v x e)
        | subst v x (FixV e) = FixV (subst v x e)
        | subst v x (Rec (y, e)) =
            if x = y then Rec (y, e)
            else (
                if list_mem y (free_vars v) then
                    let
                        val z = fresh_name y
                        val e_ren = rename_free y z e
                    in Rec (z, subst v x e_ren) end
                else Rec (y, subst v x e)
            )
        | subst v x (RecV (y, e)) =
            if x = y then RecV (y, e)
            else (
                if list_mem y (free_vars v) then
                    let
                        val z = fresh_name y
                        val e_ren = rename_free y z e
                    in RecV (z, subst v x e_ren) end
                else RecV (y, subst v x e)
            )
        | subst v x (Fn (y, t, e)) =
            if x = y then Fn (y, t, e)   (* x è legato, nessuna sostituzione *)
            else (
                (* Se il binder y appare nelle variabili libere di v, facciamo alpha-conversion per evitare capture *)
                if list_mem y (free_vars v) then
                    let
                        val z = fresh_name y
                        val e_ren = rename_free y z e
                    in Fn (z, t, subst v x e_ren) end
                else Fn (y, t, subst v x e)
            )
        | subst v x (Let (y, t, e1, e2)) =
            if x = y then Let (y, t, subst v x e1, e2)  (* x è riassegnato in e2 *)
            else (
                if list_mem y (free_vars v) then
                    let
                        val z = fresh_name y
                        val e2_ren = rename_free y z e2
                    in Let (z, t, subst v x e1, subst v x e2_ren) end
                else Let (y, t, subst v x e1, subst v x e2)
            )
        | subst v x (LetCBN (y, t, e1, e2)) =
            if x = y then LetCBN (y, t, subst v x e1, e2)  (* x è riassegnato in e2 *)
            else (
                if list_mem y (free_vars v) then
                    let
                        val z = fresh_name y
                        val e2_ren = rename_free y z e2
                    in LetCBN (z, t, subst v x e1, subst v x e2_ren) end
                else LetCBN (y, t, subst v x e1, subst v x e2)
            )
        | subst v x (Record fields) = Record (List.map (fn (lab, e) => (lab, subst v x e)) fields)
        | subst v x (Proj (lab, e)) = Proj (lab, subst v x e)
        | subst v x (Cast (t, e)) = Cast (t, subst v x e)
end;
