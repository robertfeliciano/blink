open OUnit2

let assert_contains ~substring text =
  assert_bool
    (Printf.sprintf "Expected %S in:\n%s" substring text)
    (Core.String.is_substring text ~substring)

let assert_diagnostic ?(forbidden = []) expected message =
  List.iter (fun substring -> assert_contains ~substring message) expected;
  List.iter
    (fun substring ->
      assert_bool
        (Printf.sprintf "Unexpected %S in:\n%s" substring message)
        (not (Core.String.is_substring message ~substring)))
    forbidden
