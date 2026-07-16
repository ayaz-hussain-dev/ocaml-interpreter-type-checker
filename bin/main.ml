let read_all channel =
  let buffer = Buffer.create 256 in
  (try
     while true do
       Buffer.add_string buffer (input_line channel);
       Buffer.add_char buffer '\n'
     done
   with End_of_file -> ());
  Buffer.contents buffer

let source_from_args () =
  match Array.to_list Sys.argv with
  | [_] -> read_all stdin
  | [_; "-e"; expression] -> expression
  | [_; filename] ->
      let channel = open_in filename in
      Fun.protect ~finally:(fun () -> close_in channel) (fun () -> read_all channel)
  | _ ->
      prerr_endline "Usage: mini-lang [-e \"expression\" | file]";
      exit 2

let () =
  let source = source_from_args () in
  try
    let result = Mini_lang.Interpreter.run source in
    Printf.printf "type: %s\nvalue: %s\n"
      (Mini_lang.Ast.string_of_typ result.typ)
      (Mini_lang.Evaluator.string_of_value result.value)
  with
  | Mini_lang.Lexer.Lex_error message
  | Mini_lang.Parser.Parse_error message
  | Mini_lang.Typechecker.Type_error message
  | Mini_lang.Evaluator.Runtime_error message ->
      prerr_endline ("error: " ^ message);
      exit 1
