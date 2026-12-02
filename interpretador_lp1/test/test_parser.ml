open Interpretador_lp1.Datatypes
open Interpretador_lp1.Parser

let expect_parse_error (code : string) : bool =
  try
    let _ = parse_string code in
    false
  with Failure _ -> true

let () =
  (* 1. Caso válido simples *)
  let ast = parse_string "let x : int = 10 in { x }" in
  assert (ast = Let ("x", TInt, Num 10, Id "x"));

  (* 2. Precedência e associatividade à esquerda em aritmética *)
  let ast_prec = parse_string "1 + 2 * 3 - 4 / 2" in
  assert (ast_prec =
    Binop (Sub,
      Binop (Sum, Num 1, Binop (Mul, Num 2, Num 3)),
      Binop (Div, Num 4, Num 2)));

  (* 3. Associatividade à direita na atribuição e precedência com sequência *)
  let ast_asg_seq = parse_string "x := y := 5; !x" in
  assert (ast_asg_seq =
    Seq (Asg ("x", Asg ("y", Num 5)), Deref (Id "x")));

  (* 4. Tipos ref aninhados, not, new, if e while *)
  let ast_ref_ctrl =
    parse_string "let r : ref ref bool = new (new true) in { if not !(!r) then () else { while false do { () } } }"
  in
  assert (ast_ref_ctrl =
    Let ("r", TRef (TRef TBool), New (New (Bool true)),
      If (Not (Deref (Deref (Id "r"))),
        Unit,
        Whi (Bool false, Unit))));

  (* 5. Casos de erro sintático *)
  assert (expect_parse_error "let x : int = true in x ");
  assert (expect_parse_error "if true then 1 else 2 }");
  assert (expect_parse_error "while true do { 1 ");
  assert (expect_parse_error "1 + := 2");
  assert (expect_parse_error "10 20");

  print_endline "Testes do Parser passaram!"