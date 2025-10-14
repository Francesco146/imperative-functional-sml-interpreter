(* =============================================================================
 * Scopo: Wrapper per Generazione di Numeri Casuali
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo fornisce un'interfaccia semplificata alla libreria Random di SML
 * per supportare operazioni non-deterministiche nell'interprete. Utilizzato per
 * il costrutto Choice che richiede selezione casuale tra alternative.
 * 
 * ===== FUNZIONALITÀ PRINCIPALI =====
 *
 * 1. Generatore RNG:
 *    - Inizializzazione del generatore di numeri casuali
 *    - Stato condiviso per consistenza
 *
 * 2. Generazione Numeri:
 *    - rand(): Genera numero reale tra 0.0 e 1.0
 *    - Usato per decisioni binarie e choice non-deterministici
 * ============================================================================= *)

(* Carica la libreria Random per supportare operazioni non-deterministiche *)
load "Random";

structure RandomUtil = struct
    (* Generatore di numeri casuali condiviso
     * Inizializzato una volta per l'intera esecuzione
     *)
    val rng = Random.newgen();

    (* Genera un numero casuale tra 0 e 1
     * 
     * Scopo: Fornire sorgente di casualità per scelte non-deterministiche
     * 
     * Parametri: Nessuno (unit)
     * Restituisce: real tra 0.0 (incluso) e 1.0 (escluso)
     * 
     * Comportamento:
     *   - Usa il generatore condiviso rng
     *   - Ogni chiamata produce un valore differente
     *   - Distribuzione uniforme
     * 
     * Utilizzo:
     *   Per scelte binarie: rand() < 0.5
     *)
    fun rand() = Random.random rng;
end;
