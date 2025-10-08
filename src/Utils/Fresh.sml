(* Utility per generare nomi nuovi *)

structure Fresh = struct
    (* Contatore per generare nomi freschi *)
    val fresh_counter = ref 0

    fun fresh_name base = (
            fresh_counter := !fresh_counter + 1;
            base ^ "_" ^ makestring(!fresh_counter)
    );
end;
