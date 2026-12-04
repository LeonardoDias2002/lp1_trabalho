(* ===== Datatypes para Tipos, Operações Binárias e ASTs =====  *) 

type tp =
  | TInt
  | TBool
  | TUnit
  | TRef of tp
  
type bop = 
  | Or
  | And
  | Eq
  | Lt
  | Gt
  | Le
  | Ge
  | Sum
  | Sub
  | Mul
  | Div

type ast =
  | Num of int
  | Id of string
  | Bool of bool
  | Not of ast 
  | Binop of bop * ast * ast
  | Let of string * tp * ast * ast 
  | If of ast * ast * ast
    (* construçoes imperativas *)
  | Unit
  | Deref of ast
  | New of ast
  | Asg of string * ast (* x := e *)
  | Seq of ast * ast 
  | Whi of ast * ast 
  | Loc of int

  (* =====  Valores, Ambiente de Execução e Memória =====  *) 
type value = 
  | VNum of int
  | VBool of bool 
  | VUnit
  | VLoc of int
and runEnv = 
  (string * value) list 
      
type memory = (int * value) list

(* ===== Funções auxiliares de inserção e busca em listas =====  *) 
let insert k v lst = (k, v) :: lst

let rec lookup k lst = 
  match lst with 
  | [] -> None  
  | (k', v) :: t -> if k = k' then Some v else lookup k t 


(* ==== Funções auxiliares para imprimir resultados =====  *)
let string_of_value (v: value) : string =
  match v with
  | VNum n  -> string_of_int n
  | VBool b -> string_of_bool b
  | VUnit -> "unit"
  | VLoc l -> "address " ^ string_of_int l

let rec string_of_type (t : tp) : string =
  match t with
  | TInt  -> "int"
  | TBool -> "bool"
  | TUnit -> "unit"
  | TRef x -> "ref " ^ string_of_type x

let rec string_of_memory (mem : memory) : string =
  match mem with
  | [] -> ""
  | (loc, v) :: t -> "(Loc " ^ string_of_int loc ^ ": " ^ string_of_value v ^ ")\n" ^ string_of_memory t

(* ===== Datatype para Tokens =====  *) 
type token =
  | ID of string
  | NUM of int
  | TRUE | FALSE
  | LET  | IN
  | LBRAC | RBRAC
  | LPAR | RPAR
  | NEW
  | COLON
  | TINT | TBOOL | TUNIT | TREF
  | UNIT
  | EQ
  | IF | THEN | ELSE
  | WHILE | DO
  | ASG
  | SUM | SUB | MUL | DIV
  | LT | GT | LE | GE
  | AND | OR | NOT
  | DEREF
  | SEQ
  | EOF