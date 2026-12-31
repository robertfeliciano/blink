{
open Parser

exception SyntaxError of string

let decode_escape = function
  | 'n' -> '\n'
  | 'r' -> '\r'
  | 't' -> '\t'
  | c -> c

let normalize_number (input: string) : string =
  input |> String.split_on_char '_' |> String.concat ""

let float_from_sci (input: string) : float = 
  let input = normalize_number input in
  let reg = Str.regexp "[eE]" in
  let parts = Str.split reg input in 
  match parts with 
  | [base; exp] -> (float_of_string base) *. (10. ** (float_of_string exp))
  | _ -> raise (SyntaxError (Printf.sprintf "Bad format for scientific notation: %s" input))

}

let digit = ['0'-'9']
let alpha = ['a'-'z' 'A'-'Z']
let hex_digit = digit | ['a'-'f' 'A'-'F']
let simple_escape = ['n' 'r' 't' '\\' '"' '\'']
let plain_char = [' '-'~'] # ['\\' '\'']

(* Regexes for tokens *)
let leading_digit_group = digit digit? digit?
let separated_digits = leading_digit_group ('_' digit digit digit)+
let number_digits = digit+ | separated_digits
let int = number_digits
let decimal = number_digits '.' digit+
let scientific = number_digits ('E'|'e') '-'? digit+
let id = alpha (alpha | digit | '_' | '\'')*
let generic_type_param = ['A'-'Z']

let whitespace = [' ' '\t']+
let newline = '\r' | '\n' | "\r\n"
let sint = 'i' ("8"|"16"|"32"|"64"|"128")
let uint = 'u' ("8"|"16"|"32"|"64"|"128")

rule read = parse 
  | whitespace { read lexbuf }
  | newline { Lexing.new_line lexbuf ; read lexbuf }
  | "(" { LPAREN }
  | ")" { RPAREN }
  | "{" { LBRACE }
  | "}" { RBRACE }
  | "[" { LBRACKET }
  | "]" { RBRACKET }
  | "," { COMMA }
  | "." { DOT }
  | ".." { RANGE }
  | "..=" { RANGE_INCL }
  | ":" { COLON }
  (* | "::" { COLCOL } *)
  | ";" { SEMI }
  | "=" { EQUAL }
  | "=>" { ARROW }
  | "->" { THIN_ARROW }
  | "+" { PLUS }
  | "-" { MINUS }
  | "*" { MULT } 
  | "/" { DIV }
  | "@" { AT }
  | "%" { MOD }
  | "**" { POW }
  | "<<<" { LAUNCH_OPEN }
  | "<<" { LTLT }
  | ">>" { GTGT }
  | ">>>" { GTGTGT }
  | "^"  { CARET }
  | "&"  { AMP }
  | "|"  { BOR }
  | "~"  { TILDE }
  | "+=" { PLUEQ }
  | "-=" { MINEQ }
  | "*=" { TIMEQ }
  | "/=" { DIVEQ }
  | "%=" { MODEQ }
  | "@=" { ATEQ }
  | "**=" { POWEQ }
  | "<<=" { LTLTEQ }
  | ">>=" { GTGTEQ }
  | ">>>=" { GTGTGTEQ }
  | "^=" { CARETEQ }
  | "&=" { AMPEQ }
  | "|=" { BOREQ }
  | "<" { LT }
  | "<=" { LTE }
  | ">" { GT }
  | ">=" { GTE }
  | "!=" { NEQ }
  | "==" { EQEQ }
  | "and" { AND }
  | "or" { OR }
  | "xor" { XOR }
  | "not" { NOT }
  | "let" { LET }
  | "new" { NEW }
  | "const" { CONST }
  | "mut" { MUT }
  | "shared" { SHARED }
  | "type" { TYPE }
  | "void" { TVOID }
  | "i8"   { Ti8 }
  | "i16"  { Ti16 }
  | "i32"  { Ti32 }
  | "i64"  { Ti64 }
  | "i128" { Ti128 }
  | "u8"   { Tu8 }
  | "u16"  { Tu16 }
  | "u32"  { Tu32 }
  | "u64"  { Tu64 }
  | "u128" { Tu128 }
  | "f32" { Tf32 }
  | "f64" { Tf64 }
  | "string" { TSTRING }
  | "char" { TCHAR }
  | "bool" { TBOOL }
  | "null" { NULL }
  | "inline" { INLINE }
  | "requires" { REQUIRES }
  | "ensures" { ENSURES }
  | "assert" { ASSERT }
  | "pure" { PURE }
  | "import" { IMPORT }
  | "enable" { ENABLE }
  | "from" { FROM }
  | "export" { EXPORT }
  | "fun" { FUN }
  | "if" { IF }
  | "in" { IN }
  | "else" { ELSE }
  | "for" { FOR }
  | "by" { BY }
  | "while" { WHILE }
  | "break" { BREAK }
  | "continue" { CONT }
  | "return" { RETURN }
  (* | "static" { STATIC } *)
  | "true" { TRUE }
  | "false" { FALSE }
  (* | "where" { WHERE }
  | "enable" { ENABLE } *)
  | "class" { CLASS }
  | "free"   { FREE }
  | "impl" { IMPLS }
  | "interface" { INTERFACE }
  (* | "global" { GLOBAL } *)
  | "?" { QMARK }
  | "as" { AS }
  | "fn" { FN }
  (* | "lambda" { LAMBDA } *)
  | "//" { read_single_line_comment lexbuf }
  | "/*" { read_multi_line_comment lexbuf } 
  (* | "?" { OPT_TYPE } *)
  | "_" { IDENT "_" }
  | id { IDENT (Lexing.lexeme lexbuf) }
  | int { INT (Z.of_string (normalize_number (Lexing.lexeme lexbuf))) }
  | decimal { FLOAT (float_of_string (normalize_number (Lexing.lexeme lexbuf))) }
  | scientific { FLOAT (float_from_sci (Lexing.lexeme lexbuf)) }
  | '\'' (plain_char as c) '\'' { CHAR c }
  | '\'' '\\' (simple_escape as c) '\'' { CHAR (decode_escape c) }
  | "'\\0'" { CHAR '\000' }
  | "'\\x" (hex_digit hex_digit as byte) '\''
      { CHAR (Char.chr (int_of_string ("0x" ^ byte))) }
  | '\'' { raise (SyntaxError "Invalid character literal: expected one printable ASCII character or a valid escape between single quotes.") }
  | '"' { read_string (Buffer.create 17) lexbuf }
  | eof { EOF }
  | _ as c { raise (SyntaxError ("Unexpected character: " ^ (String.make 1 c))) }

and read_single_line_comment = parse 
  | newline { Lexing.new_line lexbuf ; read lexbuf }
  | eof { EOF }
  | _ { read_single_line_comment lexbuf }

and read_multi_line_comment = parse 
  | "*/" { read lexbuf }
  | newline { Lexing.new_line lexbuf ; read_multi_line_comment lexbuf }
  | eof { raise (SyntaxError "Lexing error: Unexpected EOF in comment.") }
  | _ { read_multi_line_comment lexbuf }

and read_string buf = parse 
  | '"' { STRING (Buffer.contents buf) }
  | '\\' { read_escaped_char lexbuf |> Buffer.add_char buf ; read_string buf lexbuf }
  | eof { raise (SyntaxError "Lexing error: Unexpected EOF in string.") }
  | _ { Lexing.lexeme lexbuf |> Buffer.add_string buf ; read_string buf lexbuf }

and read_escaped_char = parse 
  | simple_escape as c { decode_escape c }
  | _ { raise (SyntaxError ("Lexing error: Unexpected escape used on char " ^ (Lexing.lexeme lexbuf))) }
