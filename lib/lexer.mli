type token =
  | TIntLit of int
  | TIdent of string
  | TTrue
  | TFalse
  | TLet
  | TIn
  | TIf
  | TThen
  | TElse
  | TFun
  | TIntType
  | TBoolType
  | TPlus
  | TMinus
  | TStar
  | TSlash
  | TEqEq
  | TLt
  | TAssign
  | TArrow
  | TColon
  | TLParen
  | TRParen
  | TEOF

exception Lex_error of string

val tokenize : string -> token list
val string_of_token : token -> string
