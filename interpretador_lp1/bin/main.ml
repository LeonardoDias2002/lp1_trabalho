open Interpretador_lp1
open Datatypes
open Scanner
open Parser
open TypeInfer
open Eval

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
  | TUnit -> "Tunit"
  | TRef x -> "ref " ^ string_of_type x

(* ==== Interpretador =====  *)
let interpreter (codigo : string) : string =
  try
    let ast = parse_string codigo in
    let t = type_of [] ast in
    let v = eval    [] ast []  in
    (match v with
     | (v1, mem) -> (string_of_value v1) ^ " : "  ^ (string_of_type t))
  with
  | Erro_Lexico pos -> "Erro léxico na posição " ^ string_of_int pos
  | Failure msg -> "Erro sintático - " ^ msg
  | TypeError msg    -> "Erro de tipo - " ^ msg
  | RunTimeError msg -> "Erro de execuçao - " ^ msg

(* ==== Leitura de Arquivo (Moderno - OCaml >= 4.14) ==== *)
let ler_arquivo (caminho : string) : string =
  In_channel.with_open_text caminho In_channel.input_all

(* ==== Modo Interativo (REPL) ==== *)
let rec repl () =
  print_string "L2> ";
  flush stdout;
  try
    let input = read_line () in
    if input = "exit" || input = "quit" then ()
    else if input = "" then repl ()
    else (
      print_endline (interpreter input);
      repl ()
    )
  with
  | End_of_file -> () (* Permite sair com Ctrl+D *)
  | exn ->
      print_endline ("Erro fatal: " ^ Printexc.to_string exn);
      repl ()

(* ==== Ponto de Entrada ==== *)
let () =
  if Array.length Sys.argv >= 2 then
    (* MODO ARQUIVO: Executa o arquivo de texto passado como argumento *)
    let caminho = Sys.argv.(1) in
    try
      let codigo = ler_arquivo caminho in
      print_endline (interpreter codigo)
    with
    | Sys_error msg -> prerr_endline ("Erro ao ler o arquivo: " ^ msg)
  else (
    (* MODO INTERATIVO: Se não passar arquivo, abre o prompt *)
    print_endline "Bem-vindo ao Interpretador L2!";
    print_endline "Digite seu código L2 (ou 'exit' / Ctrl+D para sair).";
    repl ()
  )
