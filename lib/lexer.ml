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

let string_of_token = function
  | TIntLit n -> string_of_int n
  | TIdent s -> s
  | TTrue -> "true"
  | TFalse -> "false"
  | TLet -> "let"
  | TIn -> "in"
  | TIf -> "if"
  | TThen -> "then"
  | TElse -> "else"
  | TFun -> "fun"
  | TIntType -> "int"
  | TBoolType -> "bool"
  | TPlus -> "+"
  | TMinus -> "-"
  | TStar -> "*"
  | TSlash -> "/"
  | TEqEq -> "=="
  | TLt -> "<"
  | TAssign -> "="
  | TArrow -> "->"
  | TColon -> ":"
  | TLParen -> "("
  | TRParen -> ")"
  | TEOF -> "<eof>"

let is_digit c = c >= '0' && c <= '9'
let is_alpha c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c = '_'
let is_alnum c = is_alpha c || is_digit c

let keyword_or_ident = function
  | "true" -> TTrue
  | "false" -> TFalse
  | "let" -> TLet
  | "in" -> TIn
  | "if" -> TIf
  | "then" -> TThen
  | "else" -> TElse
  | "fun" -> TFun
  | "int" -> TIntType
  | "bool" -> TBoolType
  | name -> TIdent name

let tokenize source =
  let length = String.length source in
  let rec scan i acc =
    if i >= length then List.rev (TEOF :: acc)
    else
      match source.[i] with
      | ' ' | '\t' | '\r' | '\n' -> scan (i + 1) acc
      | '#' ->
          let rec skip_comment j =
            if j >= length || source.[j] = '\n' then j else skip_comment (j + 1)
          in
          scan (skip_comment (i + 1)) acc
      | '+' -> scan (i + 1) (TPlus :: acc)
      | '*' -> scan (i + 1) (TStar :: acc)
      | '/' -> scan (i + 1) (TSlash :: acc)
      | '<' -> scan (i + 1) (TLt :: acc)
      | ':' -> scan (i + 1) (TColon :: acc)
      | '(' -> scan (i + 1) (TLParen :: acc)
      | ')' -> scan (i + 1) (TRParen :: acc)
      | '-' when i + 1 < length && source.[i + 1] = '>' ->
          scan (i + 2) (TArrow :: acc)
      | '-' -> scan (i + 1) (TMinus :: acc)
      | '=' when i + 1 < length && source.[i + 1] = '=' ->
          scan (i + 2) (TEqEq :: acc)
      | '=' -> scan (i + 1) (TAssign :: acc)
      | c when is_digit c ->
          let rec consume j =
            if j < length && is_digit source.[j] then consume (j + 1) else j
          in
          let j = consume (i + 1) in
          let value = int_of_string (String.sub source i (j - i)) in
          scan j (TIntLit value :: acc)
      | c when is_alpha c ->
          let rec consume j =
            if j < length && is_alnum source.[j] then consume (j + 1) else j
          in
          let j = consume (i + 1) in
          let word = String.sub source i (j - i) in
          scan j (keyword_or_ident word :: acc)
      | c ->
          raise (Lex_error (Printf.sprintf "Unexpected character '%c' at offset %d" c i))
  in
  scan 0 []
