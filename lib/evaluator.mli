type value

exception Runtime_error of string

val evaluate : Ast.expr -> value
val string_of_value : value -> string
