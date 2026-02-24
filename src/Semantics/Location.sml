structure Location = struct
    
    val counter = ref 0

    fun fresh_loc () = (
        counter := !counter + 1;
        "l" ^ Int.toString(!counter)
    )
end
