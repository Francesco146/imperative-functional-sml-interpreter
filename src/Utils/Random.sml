(* Wrapper per operazioni casuali *)

(* Carica la libreria Random per supportare operazioni non-deterministiche *)
load "Random";

structure RandomUtil = struct
    val rng = Random.newgen();

    (* Genera un numero casuale tra 0 e 1 *)
    fun rand() = Random.random rng;
end;
