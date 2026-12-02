open Interpretador_lp1.Datatypes
open Interpretador_lp1.Eval

let expect_runtime_error (env : runEnv) (e : ast) (mem : memory) : bool =
  try
    let _ = eval env e mem in
    false
  with RunTimeError _ -> true

let () =
  (* Operações aritméticas, relacionais e lógicas *)
  let valor, _ = eval [] (Binop (Sum, Num 2, Binop (Mul, Num 3, Num 4))) [] in
  assert (valor = VNum 14);
  let v_le, _ = eval [] (Binop (Le, Num 4, Num 4)) [] in
  assert (v_le = VBool true);
  let v_ge, _ = eval [] (Binop (Ge, Num 3, Num 5)) [] in
  assert (v_ge = VBool false);
  let v_not, _ = eval [] (Not (Binop (And, Bool true, Bool false))) [] in
  assert (v_not = VBool true);

  (* If verdadeiro e falso *)
  let v_if_t, _ = eval [] (If (Bool true, Num 10, Num 20)) [] in
  assert (v_if_t = VNum 10);
  let v_if_f, _ = eval [] (If (Bool false, Num 10, Num 20)) [] in
  assert (v_if_f = VNum 20);

  (* Let com sombreamento de variável *)
  let ast_shadow =
    Let ("x", TInt, Num 10,
      Binop (Sum, Id "x", Let ("x", TInt, Num 20, Id "x")))
  in
  let v_shadow, _ = eval [] ast_shadow [] in
  assert (v_shadow = VNum 30);

  (* Memória: new, !, := e atualização sem duplicar endereço *)
  let ast_op_mem =
    Let ("x", TRef TInt, New (Num 10),
      Asg ("x", Binop (Sum, Deref (Id "x"), Num 5)))
  in
  let valor_mem, mem_op = eval [] ast_op_mem [] in
  assert (valor_mem = VUnit);
  assert (mem_op = [(0, VNum 15)]);

  (* Referência de referência *)
  let v_ref_ref, mem_ref_ref = eval [] (Deref (Deref (New (New (Num 9))))) [] in
  assert (v_ref_ref = VNum 9);
  assert (mem_ref_ref = [(1, VLoc 0); (0, VNum 9)]);

  (* While e sequência *)
  let ast_while =
    Let ("x", TRef TInt, New (Num 0),
      Whi (Binop (Lt, Deref (Id "x"), Num 5),
        Asg ("x", Binop (Sum, Deref (Id "x"), Num 1))))
  in
  let valor_while, mem_while = eval [] ast_while [] in
  assert (valor_while = VUnit);
  assert (mem_while = [(0, VNum 5)]);

  let ast_seq =
    Let ("x", TRef TInt, New (Num 0),
      Seq (Asg ("x", Num 10), Asg ("x", Num 20)))
  in
  let valor_seq, mem_seq = eval [] ast_seq [] in
  assert (valor_seq = VUnit);
  assert (mem_seq = [(0, VNum 20)]);

  (* Erros de execução *)
  assert (expect_runtime_error [] (Let ("x", TInt, Num 10, Asg ("x", Num 5))) []);
  assert (expect_runtime_error [] (Let ("x", TRef TInt, New (Num 10), Deref (Id "y"))) []);
  assert (expect_runtime_error [] (Deref (Num 10)) []);
  assert (expect_runtime_error [] (Asg ("x", Num 5)) []);
  assert (expect_runtime_error [] (Binop (Div, Num 10, Num 0)) []);
  assert (expect_runtime_error [] (Id "nao_existe") []);

  print_endline "Testes do Eval passaram!"