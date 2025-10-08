(* Utility per stampare colorato *)

structure Colors = struct
    (* Colori base *)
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
    
    (* Funzioni helper *)
    fun colored color text = color ^ text ^ reset
    
    fun print_colored color text = 
        TextIO.print(colored color text)
    
    fun println_colored color text = 
        TextIO.print(colored color (text ^ "\n"))
    
    fun error msg = println_colored red ("❌ Errore: " ^ msg)
    fun success msg = println_colored green ("✓ Successo: " ^ msg)
    fun warning msg = println_colored yellow ("⚠ Attenzione: " ^ msg)
    fun info msg = println_colored cyan ("ℹ Info: " ^ msg)
    
    (* Combina stili *)
    fun bold_red text = colored (bold ^ red) text
    fun bold_green text = colored (bold ^ green) text
    fun underline_blue text = colored (underline ^ blue) text
end
