open Mini_lang

let assert_result source expected_type expected_value =
  let result = Interpreter.run source in
  let actual_type = Ast.string_of_typ result.typ in
  let actual_value = Evaluator.string_of_value result.value in
  if actual_type <> expected_type then
    failwith
      (Printf.sprintf "For %S expected type %s but found %s" source expected_type actual_type);
  if actual_value <> expected_value then
    failwith
      (Printf.sprintf "For %S expected value %s but found %s" source expected_value actual_value)

let assert_type_error source =
  try
    ignore (Interpreter.run source);
    failwith (Printf.sprintf "Expected a type error for %S" source)
  with Typechecker.Type_error _ -> ()

let () =
  assert_result "1 + 2 * 3" "int" "7";
  assert_result "let x = 10 in x - 3" "int" "7";
  assert_result "if 4 < 8 then 11 else 22" "int" "11";
  assert_result "let inc = fun (x : int) -> x + 1 in inc 41" "int" "42";
  assert_result
    "let twice = fun (f : int -> int) -> fun (x : int) -> f (f x) in let inc = fun (n : int) -> n + 1 in twice inc 5"
    "int" "7";
  assert_type_error "1 + true";
  assert_type_error "if 1 then 2 else 3";
  assert_type_error "(fun (x : int) -> x) false";
  print_endline "All interpreter tests passed."
