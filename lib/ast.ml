type typ =
  | TInt
  | TBool
  | TFun of typ * typ

type binop = Add | Sub | Mul | Div | Eq | Lt

type expr =
  | Int of int
  | Bool of bool
  | Var of string
  | Binop of binop * expr * expr
  | If of expr * expr * expr
  | Let of string * expr * expr
  | Fun of string * typ * expr
  | App of expr * expr

let rec string_of_typ = function
  | TInt -> "int"
  | TBool -> "bool"
  | TFun (left, right) ->
      let left_text =
        match left with
        | TFun _ -> "(" ^ string_of_typ left ^ ")"
        | _ -> string_of_typ left
      in
      left_text ^ " -> " ^ string_of_typ right
