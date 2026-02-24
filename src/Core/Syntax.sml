structure Syntax = struct
    
    datatype oper = Plus      
                  | Minus     
                  | Times     
                  | Div       
                  | Mod       
                  | Eq        
                  | NEQ       
                  | LT        
                  | LTEQ      
                  | GT        
                  | GTEQ      
                  | And       
                  | Or        

    datatype expr =
        Integer of int                             
        | Boolean of bool                          
        | Op of expr * oper * expr                 
        | Not of expr                              
        | If of expr * expr * expr                 
        | Assign of expr * expr                    
        | Deref of expr                            
        | Loc of string                            
        | Ref of expr                              
        | Skip                                     
        | Seq of expr * expr                       
        | While of expr * expr                     
        | Choice of expr * expr                    
        | Parallel of expr * expr                  
        | Await of expr * expr                     
        | Record of (string * expr) list           
        | Proj of string * expr                    
        | Cast of type_L1 * expr                   
        | Var of string                            
        | Fn of string * type_L1 * expr            
        | App of expr * expr                       
        | AppCBN of expr * expr                    
        | Let of string * type_L1 * expr * expr    
        | LetCBN of string * type_L1 * expr * expr 
        | Fix of expr                              
        | FixV of expr                             
        | Rec of string * expr                     
        | RecV of string * expr                    
end;
