open Ast

module Environment = Map.Make (String)

type value =
  | VInt of int
  | VBool of bool
  | VClosure of string * expr * value Environment.t

exception Runtime_error of string

let string_of_value = function
  | VInt value -> string_of_int value
  | VBool value -> string_of_bool value
  | VClosure _ -> "<function>"

let as_int context = function
  | VInt value -> value
  | _ -> raise (Runtime_error (context ^ " expected an integer"))

let rec evaluate_with_env env = function
  | Int value -> VInt value
  | Bool value -> VBool value
  | Var name ->
      (match Environment.find_opt name env with
       | Some value -> value
       | None -> raise (Runtime_error ("Unbound variable: " ^ name)))
  | Binop (operator, left, right) ->
      let left_value = evaluate_with_env env left in
      let right_value = evaluate_with_env env right in
      (match operator with
       | Add -> VInt (as_int "Addition" left_value + as_int "Addition" right_value)
       | Sub -> VInt (as_int "Subtraction" left_value - as_int "Subtraction" right_value)
       | Mul -> VInt (as_int "Multiplication" left_value * as_int "Multiplication" right_value)
       | Div ->
           let divisor = as_int "Division" right_value in
           if divisor = 0 then raise (Runtime_error "Division by zero")
           else VInt (as_int "Division" left_value / divisor)
       | Lt -> VBool (as_int "Comparison" left_value < as_int "Comparison" right_value)
       | Eq ->
           (match left_value, right_value with
            | VInt a, VInt b -> VBool (a = b)
            | VBool a, VBool b -> VBool (a = b)
            | _ -> raise (Runtime_error "Invalid equality comparison")))
  | If (condition, yes_branch, no_branch) ->
      (match evaluate_with_env env condition with
       | VBool true -> evaluate_with_env env yes_branch
       | VBool false -> evaluate_with_env env no_branch
       | _ -> raise (Runtime_error "If condition must be boolean"))
  | Let (name, value, body) ->
      let evaluated = evaluate_with_env env value in
      evaluate_with_env (Environment.add name evaluated env) body
  | Fun (parameter, _, body) -> VClosure (parameter, body, env)
  | App (function_expr, argument_expr) ->
      let function_value = evaluate_with_env env function_expr in
      let argument_value = evaluate_with_env env argument_expr in
      (match function_value with
       | VClosure (parameter, body, closure_env) ->
           evaluate_with_env (Environment.add parameter argument_value closure_env) body
       | _ -> raise (Runtime_error "Attempted to call a non-function"))

let evaluate expression = evaluate_with_env Environment.empty expression
