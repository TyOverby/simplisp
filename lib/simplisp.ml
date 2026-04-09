open! Core

let parse s = 
  let tokens = 
    (* break input string up into a list of tokens, where whitespace can
       separate tokens, but also the '(' and ')' symbols break up tokens as
       well.  This is done using a hack where we pad parens with whitespace so
       that `split_on_chars` will cut them correctly. 

       Note: this approach is cute, but is not robust!  For example, it doesn't
       handle strings with whitespace or parens inside of them.  If you want to
       see what it looks like when you try to make a robust s-expression parser, 
       check out [Snoot](https://github.com/TyOverby/snoot) which I wrote ~10
       years ago to handle unicode, continue parsing after the first error, 
       avoid copying the input program string, produce good looking error message *)
    s 
    |> String.substr_replace_all ~pattern:"(" ~with_:" ( "
    |> String.substr_replace_all ~pattern:")" ~with_:" ) "
    |> String.split_on_chars ~on:[' '; '\n'; '\t' ]
    |> List.filter ~f:(Fn.non String.is_empty) 
  in
  (* March through the tokens, accumulating elements on a single list level into `acc`. *)
  let rec loop ~open_parens ~tokens ~acc =
    match tokens with 
    | [] -> [], open_parens, acc
    | "(" :: tokens -> 
      let open_parens = open_parens + 1 in
      let tokens, open_parens, inside_parens = loop ~open_parens ~tokens ~acc:[] in
      let acc = Sexp.List (List.rev inside_parens) :: acc in
      loop ~tokens ~open_parens ~acc
    | ")" :: tokens -> 
      if open_parens < 1 then failwith "unexpected closing paren";
      tokens, open_parens - 1, acc
    | atom :: tokens -> loop ~tokens ~open_parens ~acc:(Atom atom :: acc)
  in 
  let _, open_parens, acc = loop ~tokens ~open_parens:0 ~acc:[] in
  if open_parens > 0 then failwith "unclosed paren in input";
  match List.rev acc with 
  | [ s ] -> s
  | other -> List other
;;

let greet name = 
  print_endline ("hello " ^ name)
