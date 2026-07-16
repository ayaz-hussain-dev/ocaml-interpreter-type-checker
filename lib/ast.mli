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

val string_of_typ : typ -> string
