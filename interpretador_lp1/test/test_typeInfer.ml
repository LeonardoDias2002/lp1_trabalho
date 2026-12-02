open Interpretador_lp1.Datatypes
open Interpretador_lp1.TypeInfer

let expect_type_error (env : tyenv) (e : ast) : bool =
  try
    let _ = type_of env e in
    false
  with TypeError _ -> true

let () =
  (* Soma válida e inválida *)
  assert (type_of [] (Binop (Sum, Num 2, Num 3)) = TInt);
  assert (expect_type_error [] (Binop (Sum, Num 2, Bool true)));

  (* Operadores relacionais (including Le e Ge) e lógicos *)
  assert (type_of [] (Binop (Le, Num 2, Num 3)) = TBool);
  assert (type_of [] (Binop (Ge, Num 5, Num 5)) = TBool);
  assert (type_of [] (Binop (And, Bool true, Not (Bool false))) = TBool);
  assert (expect_type_error [] (Binop (Lt, Bool true, Num 1)));
  assert (expect_type_error [] (Binop (Or, Num 1, Bool true)));
  assert (expect_type_error [] (Not (Num 0)));

  (* If válido e inválido *)
  assert (type_of [] (If (Bool true, Num 1, Num 0)) = TInt);
  assert (expect_type_error [] (If (Num 1, Num 1, Num 0)));
  assert (expect_type_error [] (If (Bool false, Num 1, Bool true)));

  (* Let válido e inválido *)
  assert (type_of [] (Let ("x", TInt, Num 10, Binop (Sum, Id "x", Num 5))) = TInt);
  assert (expect_type_error [] (Let ("x", TInt, Bool true, Binop (Sum, Id "x", Num 5))));
  assert (expect_type_error [] (Id "y"));

  (* Referências: new, !, := e ref aninhado *)
  assert (type_of [] (New (Bool false)) = TRef TBool);
  assert (type_of [] (Let ("p", TRef (TRef TInt), New (New (Num 7)), Deref (Deref (Id "p")))) = TInt);
  assert (expect_type_error [] (Deref (Num 10)));
  assert (type_of [] (Let ("x", TRef TInt, New (Num 10), Asg ("x", Num 5))) = TUnit);
  assert (expect_type_error [] (Let ("x", TRef TInt, New (Num 10), Asg ("x", Bool true))));
  assert (expect_type_error [] (Let ("x", TInt, New (Num 10), Asg ("x", Num 5))));

  (* Sequência e while válidos e inválidos *)
  assert (type_of [] (Seq (Unit, Num 99)) = TInt);
  assert (expect_type_error [] (Seq (Num 1, Num 2)));
  assert (type_of [("x", TRef TInt)] (Whi (Bool true, Seq (Asg ("x", Num 1), Asg ("x", Num 3)))) = TUnit);
  assert (expect_type_error [("x", TRef TInt)] (Whi (Bool false, Seq (Asg ("x", Num 1), Deref (Id "x")))));
  assert (expect_type_error [] (Whi (Num 1, Unit)));

  (* Locações não devem passar na verificação estática *)
  assert (expect_type_error [] (Loc 0));

  print_endline "Testes do TypeInfer passaram!"