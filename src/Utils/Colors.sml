(* =============================================================================
 * Scopo: Utility per Output Colorato e Formattato su Terminale
 * 
 * =============================================================================
 * PANORAMICA
 * =============================================================================
 * 
 * Questo modulo fornisce costanti e funzioni per stampare testo colorato e
 * formattato usando codici ANSI escape. Migliora la leggibilità dell'output
 * del REPL e dei messaggi di debug/errore.
 * 
 * ===== FUNZIONALITÀ PRINCIPALI =====
 *
 * 1. Codici Colore ANSI:
 *    - Colori base (black, red, green, yellow, blue, magenta, cyan, white)
 *    - Colori brillanti (bright_red, bright_green, ecc.)
 *
 * 2. Stili di Testo:
 *    - bold, dim, italic, underline, blink, reverse
 *
 * 3. Funzioni Helper:
 *    - colored: Applica colore a stringa
 *    - print_colored, println_colored: Stampa con colore
 *    - error, success, warning, info: Messaggi semantici preformattati
 *
 * 4. Combinazione Stili:
 *    - bold_red, bold_green, underline_blue: Combinazioni comuni
 * ============================================================================= *)

structure Colors = struct
    (* =========================================================================
     * CODICI COLORE ANSI BASE
     * ========================================================================= *)
    val black = "\027[30m"
    val red = "\027[31m"
    val green = "\027[32m"
    val yellow = "\027[33m"
    val blue = "\027[34m"
    val magenta = "\027[35m"
    val cyan = "\027[36m"
    val white = "\027[37m"
    
    (* Colori brillanti *)
    val bright_red = "\027[91m"
    val bright_green = "\027[92m"
    val bright_yellow = "\027[93m"
    val bright_blue = "\027[94m"
    val bright_magenta = "\027[95m"
    val bright_cyan = "\027[96m"
    
    (* Stili *)
    val bold = "\027[1m"
    val dim = "\027[2m"
    val italic = "\027[3m"
    val underline = "\027[4m"
    val blink = "\027[5m"
    val reverse = "\027[7m"
    
    (* Reset *)
    val reset = "\027[0m"
    
    (* =========================================================================
     * FUNZIONI HELPER DI FORMATTAZIONE
     * ========================================================================= *)
    
    (* Applica colore a una stringa con reset automatico
     * 
     * Scopo: Wrappare testo con codici colore ANSI e reset automatico
     * 
     * Parametri:
     *   - color: Codice colore ANSI (stringa)
     *   - text: Testo da colorare
     * Restituisce: Stringa con codici ANSI: "<color><text><reset>"
     * 
     * Comportamento:
     *   Concatena codice colore + testo + codice reset per garantire che
     *   il colore non "sanguini" sul resto dell'output del terminale
     *)
    fun colored color text = color ^ text ^ reset
    
    (* Stampa testo colorato senza newline
     * 
     * Scopo: Output colorato inline (senza andare a capo)
     * 
     * Parametri:
     *   - color: Codice colore ANSI
     *   - text: Testo da stampare
     * Restituisce: unit (effetto collaterale: stampa su stdout)
     *)
    fun print_colored color text = 
        TextIO.print(colored color text)
    
    (* Stampa testo colorato con newline
     * 
     * Scopo: Output colorato con a capo automatico
     * 
     * Parametri:
     *   - color: Codice colore ANSI
     *   - text: Testo da stampare
     * Restituisce: unit (effetto collaterale: stampa su stdout con \n)
     *)
    fun println_colored color text = 
        TextIO.print(colored color (text ^ "\n"))
    
    (* =========================================================================
     * FUNZIONI SEMANTICHE PREFORMATTATE
     * ========================================================================= *)
    
    (* Stampa messaggio di errore con icona e colore rosso
     * 
     * Scopo: Output standardizzato per errori
     * Formato: "❌ Errore: <messaggio>"
     *)
    fun error msg = println_colored red ("❌ Errore: " ^ msg)
    
    (* Stampa messaggio di successo con icona e colore verde
     * 
     * Scopo: Output standardizzato per operazioni riuscite
     * Formato: "✓ Successo: <messaggio>"
     *)
    fun success msg = println_colored green ("✓ Successo: " ^ msg)
    
    (* Stampa messaggio di warning con icona e colore giallo
     * 
     * Scopo: Output standardizzato per avvisi
     * Formato: "⚠ Attenzione: <messaggio>"
     *)
    fun warning msg = println_colored yellow ("⚠ Attenzione: " ^ msg)
    
    (* Stampa messaggio informativo con icona e colore cyan
     * 
     * Scopo: Output standardizzato per informazioni
     * Formato: "ℹ Info: <messaggio>"
     *)
    fun info msg = println_colored cyan ("ℹ Info: " ^ msg)
    
    (* =========================================================================
     * COMBINAZIONI DI STILI PREDEFINITE
     * ========================================================================= *)
    
    (* Testo rosso in grassetto
     * Uso tipico: Errori critici, warning gravi
     *)
    fun bold_red text = colored (bold ^ red) text
    
    (* Testo verde in grassetto
     * Uso tipico: Conferme importanti, successi critici
     *)
    fun bold_green text = colored (bold ^ green) text
    
    (* Testo blu sottolineato
     * Uso tipico: Link, riferimenti, intestazioni
     *)
    fun underline_blue text = colored (underline ^ blue) text
end
