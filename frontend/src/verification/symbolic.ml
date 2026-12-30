open Logic
module T = Typing.Typed_ast
module U = Typing.Type_util

exception Unsupported of string

let binary op x y =
  match op with
  | T.Add -> Add (x, y)
  | Sub -> Sub (x, y)
  | Mul -> Mul (x, y)
  | Div -> Div (x, y)
  | Mod -> Rem (x, y)
  | _ -> raise (Unsupported "Unsupported integer expression in refinement.")

let assignment op old rhs =
  match op with
  | T.Eq -> rhs
  | PluEq -> Add (old (), rhs)
  | MinEq -> Sub (old (), rhs)
  | TimEq -> Mul (old (), rhs)
  | DivEq -> Div (old (), rhs)
  | ModEq -> Rem (old (), rhs)
  | _ -> raise (Unsupported "Unsupported integer assignment in refinement.")

let unsupported () =
  raise (Unsupported "A refined local requires a supported integer expression.")

let term lookup =
  let known id = snd (lookup id) in
  let rec translate = function
    | T.Int (n, base) -> (Int n, base)
    | Char c -> (Int (U.char_value c), T.TUnsigned Tu8)
    | Id (id, TInt base) -> (fst (lookup id), base)
    | Cast (expr, TInt dest) as cast -> (
        let value, base = translate expr in
        let lo, hi = U.integer_bounds base in
        if U.fits_in_int_ty lo dest && U.fits_in_int_ty hi dest then
          (value, base)
        else
          match U.integer_constant ~lookup:known cast with
          | Some n -> (Int n, dest)
          | None -> unsupported ())
    | Uop (Neg, x, TInt (TSigned _ as base)) -> (Neg (fst (translate x)), base)
    | Bop (op, a, b, TInt base) ->
        let x, _ = translate a in
        let y, _ = translate b in
        (binary op x y, base)
    | _ -> unsupported ()
  in
  fun expr -> fst (translate expr)
