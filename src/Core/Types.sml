structure Types = struct
    
    type loc = string;

    datatype type_L1 =
            int                                      
            | unit                                   
            | bool                                   
            | Arrow of type_L1 * type_L1             
            | RecordType of (string * type_L1) list  
            | Ref of type_L1                         

    type typeEnv = (loc * type_L1) list

    type varEnv = (string * type_L1) list
end;
