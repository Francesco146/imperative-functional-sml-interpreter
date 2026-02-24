load "Random";

structure RandomUtil = struct
    
    val rng = Random.newgen();

    fun rand() = Random.random rng;
end;
