open Ast

exception Type_error of string

module Environment = Map.Make (String)

type environment = typ Environment.t

let expect_equal expected actual context =
  if expected <> actual then
    raise
      (Type_error
         (Printf.sprintf "%s: expected %s but found %s" context
            (string_of_typ expected) (string_of_typ actual)))

let rec infer_with_env env = function
  | Int _ -> TInt
  | Bool _ -> TBool
  | Var name ->
      (match Environment.find_opt name env with
       | Some typ -> typ
       | None -> raise (Type_error ("Unbound variable: " ^ name)))
  | Binop (operator, left, right) ->
      let left_type = infer_with_env env left in
      let right_type = infer_with_env env right in
      (match operator with
       | Add | Sub | Mul | Div ->
           expect_equal TInt left_type "Left arithmetic operand";
           expect_equal TInt right_type "Right arithmetic operand";
           TInt
       | Lt ->
           expect_equal TInt left_type "Left comparison operand";
           expect_equal TInt right_type "Right comparison operand";
           TBool
       | Eq ->
           expect_equal left_type right_type "Equality operands";
           (match left_type with
            | TInt | TBool -> TBool
            | TFun _ -> raise (Type_error "Functions cannot be compared for equality")))
  | If (condition, yes_branch, no_branch) ->
      let condition_type = infer_with_env env condition in
      expect_equal TBool condition_type "If condition";
      let yes_type = infer_with_env env yes_branch in
      let no_type = infer_with_env env no_branch in
      expect_equal yes_type no_type "If branches";
      yes_type
  | Let (name, value, body) ->
      let value_type = infer_with_env env value in
      infer_with_env (Environment.add name value_type env) body
  | Fun (parameter, parameter_type, body) ->
      let body_type =
        infer_with_env (Environment.add parameter parameter_type env) body
      in
      TFun (parameter_type, body_type)
  | App (function_expr, argument_expr) ->
      let function_type = infer_with_env env function_expr in
      let argument_type = infer_with_env env argument_expr in
      (match function_type with
       | TFun (parameter_type, result_type) ->
           expect_equal parameter_type argument_type "Function argument";
           result_type
       | _ ->
           raise
             (Type_error
                (Printf.sprintf "Attempted to call a non-function of type %s"
                   (string_of_typ function_type))))

let infer expression = infer_with_env Environment.empty expression
