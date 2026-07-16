type result = {
  typ : Ast.typ;
  value : Evaluator.value;
}

val run : string -> result
