(* Generatore di locazioni fresche per lo store
 *
 * Scopo:
 *  Fornire un generatore di identificatori di locazione univoci da usare
 *  durante le allocazioni di runtime (ad esempio nell'operatore `ref`).
 *
 * Implementazione:
 *  - Utilizziamo un contatore mutabile `counter` (reference a intero) che
 *    viene incrementato ad ogni richiesta. La funzione `fresh_loc` restituisce
 *    una stringa composta dal prefisso "l" seguito dal valore numerico
 *    corrente, garantendo in questo modo locazioni distinte all'interno di
 *    una singola esecuzione dell'interprete.
 *
 * Proprietà:
 *  - Deterministica: le chiamate successive a `fresh_loc` producono stringhe
 *    diverse e monotonicamente crescenti ("l1", "l2", ...).
 *
 * Nota di robustezza:
 *  - Questa implementazione è semplice e non previene overflow numerico se il
 *    contatore cresce oltre i limiti dell'intero della macchina, ma per uso
 *    pratico e test didattici il rischio è trascurabile.
 *)
structure Location = struct
    (* Contatore interno per produrre numeri incrementali *)
    val counter = ref 0

    (* fresh_loc : unit -> string
     * Restituisce una nuova locazione unica come stringa, es. "l1", "l2", ...
     *)
    fun fresh_loc () = (
        counter := !counter + 1;
        "l" ^ Int.toString(!counter)
    )
end
