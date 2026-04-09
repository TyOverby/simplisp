open! Core

module%test Parsing = struct
  let test_equiv s = 
    let via_simplisp = Or_error.try_with (fun () -> Simplisp.parse s) in 
    let via_core = Or_error.try_with (fun () -> Sexp.of_string s) in 
    match via_simplisp, via_core with 
    | Error _, Error _ -> ()
    | Error error, Ok _ -> 
      print_s [%message "Error only in simplisp" ~string:(s: string) (error: Error.t)]
    | Ok _, Error error -> 
      print_s [%message "Error only in core" ~string:(s: string) (error: Error.t)]
    | Ok via_simplisp, Ok via_core -> 
      if Sexp.equal via_simplisp via_core then ()
      else 
        print_s 
        [%message 
          "ERROR: differing sexps" 
          ~string:(s: string)
          (via_simplisp: Sexp.t) 
          (via_core: Sexp.t)]
  ;;
  
  let%expect_test "successes" = 
    test_equiv "()";
    test_equiv "(a b)";
    test_equiv "(a (b c))";
    test_equiv "(a (b c) (d e))";
    [%expect {| |}]
  ;;
  
  let%expect_test "failures" = 
    test_equiv ")";
    test_equiv ")(";
    test_equiv "(";
    test_equiv "(a b))";
    test_equiv "(a b()";
    [%expect {| |}]
  ;;
end 
