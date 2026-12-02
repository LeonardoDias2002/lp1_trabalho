open Interpretador_lp1.Datatypes
open Interpretador_lp1.Scanner

let expect_lex_error (code : string) : bool =
  try
    let _ = scan code in
    false
  with Erro_Lexico _ -> true

let () =
  (* 1. Caso válido com let *)
  let let_completo = scan "let x : int = 10" in
  assert (let_completo = [ LET; ID "x"; COLON; TINT; EQ; NUM 10; EOF ]);

  (* 2. Caso válido com identificadores, números e operadores *)
  let id_e_num = scan "x986      +     5 * 2 - \n(var / 8) \t> 10" in
  assert (id_e_num = [ ID "x986"; SUM; NUM 5; MUL; NUM 2; SUB; LPAR; ID "var"; DIV; NUM 8; RPAR; GT; NUM 10; EOF ]);

  (* 3. Caso válido com if, while e atribuição *)
  let if_while_atribuicao = scan "if (x > 0) then { y := 1 } else { y := 2 } while (y < 10) do { y := y + 1 }" in
  assert (if_while_atribuicao = [ IF; LPAR; ID "x"; GT; NUM 0; RPAR; THEN; LBRAC; ID "y"; ASG; NUM 1; RBRAC; ELSE; LBRAC; ID "y"; ASG; NUM 2; RBRAC; WHILE; LPAR; ID "y"; LT; NUM 10; RPAR; DO; LBRAC; ID "y"; ASG; ID "y"; SUM; NUM 1; RBRAC; EOF ]);

  (* 4. Palavras-chave, tipos, unit e operadores adicionais *)
  let palavras_e_ops = scan "true false ref bool unit () ! ; <= >= == && || not in" in
  assert (palavras_e_ops = [
    TRUE; FALSE; TREF; TBOOL; TUNIT; UNIT; DEREF; SEQ; LE; GE; EQ; EQ; AND; OR; NOT; IN; EOF
  ]);

  (* 5. Casos de erro léxico *)
  assert (expect_lex_error "10 @ 20");
  assert (expect_lex_error "12345678901234567890");
  assert (expect_lex_error "var$");
  assert (expect_lex_error "123abc");

  print_endline "Testes do Lexer passaram!"