open Ast
open Lexer

exception Parse_error of string

type state = {
  tokens : token array;
  mutable pos : int;
}

let current st =
  if st.pos < Array.length st.tokens then st.tokens.(st.pos) else TEOF

let advance st =
  let token = current st in
  st.pos <- st.pos + 1;
  token

let fail st message =
  raise (Parse_error (Printf.sprintf "%s; found %s" message (string_of_token (current st))))

let expect st expected =
  if current st = expected then ignore (advance st)
  else fail st (Printf.sprintf "Expected %s" (string_of_token expected))

let expect_ident st =
  match advance st with
  | TIdent name -> name
  | token ->
      raise (Parse_error (Printf.sprintf "Expected identifier; found %s" (string_of_token token)))

let rec parse_type st =
  let left = parse_atomic_type st in
  match current st with
  | TArrow ->
      ignore (advance st);
      TFun (left, parse_type st)
  | _ -> left

and parse_atomic_type st =
  match advance st with
  | TIntType -> TInt
  | TBoolType -> TBool
  | TLParen ->
      let typ = parse_type st in
      expect st TRParen;
      typ
  | token ->
      raise (Parse_error (Printf.sprintf "Expected type; found %s" (string_of_token token)))

let rec parse_expr st =
  match current st with
  | TLet -> parse_let st
  | TIf -> parse_if st
  | TFun -> parse_fun st
  | _ -> parse_equality st

and parse_let st =
  expect st TLet;
  let name = expect_ident st in
  expect st TAssign;
  let value = parse_expr st in
  expect st TIn;
  let body = parse_expr st in
  Let (name, value, body)

and parse_if st =
  expect st TIf;
  let condition = parse_expr st in
  expect st TThen;
  let yes_branch = parse_expr st in
  expect st TElse;
  let no_branch = parse_expr st in
  If (condition, yes_branch, no_branch)

and parse_fun st =
  expect st TFun;
  expect st TLParen;
  let parameter = expect_ident st in
  expect st TColon;
  let parameter_type = parse_type st in
  expect st TRParen;
  expect st TArrow;
  let body = parse_expr st in
  Fun (parameter, parameter_type, body)

and parse_equality st =
  let left = parse_additive st in
  match current st with
  | TEqEq ->
      ignore (advance st);
      Binop (Eq, left, parse_additive st)
  | TLt ->
      ignore (advance st);
      Binop (Lt, left, parse_additive st)
  | _ -> left

and parse_additive st =
  let rec loop left =
    match current st with
    | TPlus ->
        ignore (advance st);
        loop (Binop (Add, left, parse_multiplicative st))
    | TMinus ->
        ignore (advance st);
        loop (Binop (Sub, left, parse_multiplicative st))
    | _ -> left
  in
  loop (parse_multiplicative st)

and parse_multiplicative st =
  let rec loop left =
    match current st with
    | TStar ->
        ignore (advance st);
        loop (Binop (Mul, left, parse_application st))
    | TSlash ->
        ignore (advance st);
        loop (Binop (Div, left, parse_application st))
    | _ -> left
  in
  loop (parse_application st)

and starts_primary = function
  | TIntLit _ | TIdent _ | TTrue | TFalse | TLParen -> true
  | _ -> false

and parse_application st =
  let rec loop function_expr =
    if starts_primary (current st) then
      loop (App (function_expr, parse_primary st))
    else
      function_expr
  in
  loop (parse_primary st)

and parse_primary st =
  match advance st with
  | TIntLit value -> Int value
  | TTrue -> Bool true
  | TFalse -> Bool false
  | TIdent name -> Var name
  | TLParen ->
      let expression = parse_expr st in
      expect st TRParen;
      expression
  | token ->
      raise (Parse_error (Printf.sprintf "Expected expression; found %s" (string_of_token token)))

let parse source =
  let st = { tokens = Array.of_list (tokenize source); pos = 0 } in
  let expression = parse_expr st in
  expect st TEOF;
  expression
