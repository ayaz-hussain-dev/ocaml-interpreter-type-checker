type result = {
  typ : Ast.typ;
  value : Evaluator.value;
}

let run source =
  let expression = Parser.parse source in
  let typ = Typechecker.infer expression in
  let value = Evaluator.evaluate expression in
  { typ; value }
