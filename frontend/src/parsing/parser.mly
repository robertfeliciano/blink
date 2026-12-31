%{
open Ast

let loc (startpos:Lexing.position) (endpos:Lexing.position) (elt:'a) : 'a node =
  { elt ; loc = Range.mk_lex_range startpos endpos }

(* A named refinement is closed over its binder. Check both operands even
   after finding the binder, so a later typo cannot pass unnoticed. *)
let refinement binder predicate =
  let rec check expr =
    match expr.elt with
    | Id name ->
        if name <> binder.elt then
          raise (InvalidRefinement (expr.loc,
            Printf.sprintf "Expected refinement variable '%s', found '%s'." binder.elt name));
        true
    | Bool _ | Int _ | Float _ | Char _ -> false
    | Uop (_, operand) -> check operand
    | Call ({ elt = Id _ | Proj ({ elt = Id _; _ }, _); _ }, args) ->
        List.fold_left (fun used arg -> check arg || used) false args
    | Bop (_, left, right) ->
        let left_uses_binder = check left in
        check right || left_uses_binder
    | _ ->
        raise (InvalidRefinement (expr.loc,
          "Expected a scalar expression in a refinement predicate."))
  in
  if not (check predicate) then
    raise (InvalidRefinement (predicate.loc,
      Printf.sprintf "Refinement predicate must use '%s'." binder.elt));
  { binder; predicate }

%}

/* tokens */
%token EOF
%token <Z.t> INT
%token <float> FLOAT
%token <char> CHAR
%token NULL
%token <string> STRING
%token <string> IDENT

%token LPAREN    /* ( */
%token RPAREN    /* ) */
%token LBRACE    /* { */
%token RBRACE    /* } */
%token LBRACKET  /* [ */
%token RBRACKET  /* ] */
%token COMMA     /* , */
%token DOT       /* . */
%token RANGE     /* .. */
%token RANGE_INCL/* ..= */
%token COLON     /* : */
// %token COLCOL    /* :: */
%token SEMI      /* ; */
%token EQUAL     /* = */
%token ARROW     /* => */
%token THIN_ARROW/* -> */
%token PLUS      /* + */
%token MINUS     /* - */
%token MULT      /* * */
%token DIV       /* / */
%token AT        /* @ */
%token MOD       /* % */
%token POW       /* ** */
%token LAUNCH_OPEN /* <<< */
%token LTLT      /* << */
%token GTGT      /* >> */
%token GTGTGT    /* >>> */
%token CARET     /* ^ */
%token AMP       /* & */
%token BOR       /* | */
%token TILDE      /* ~ */
%token XOR       /* xor */
%token PLUEQ     /* += */
%token MINEQ     /* -= */
%token TIMEQ     /* *= */
%token DIVEQ     /* /= */
%token MODEQ     /* %= */
%token ATEQ      /* @= */
%token POWEQ     /* **= */
%token LTLTEQ    /* <<= */
%token GTGTEQ    /* >>= */
%token GTGTGTEQ  /* >>>= */
%token CARETEQ   /* ^= */
%token AMPEQ     /* &= */
%token BOREQ     /* |= */
%token LT        /* < */
%token LTE       /* <= */
%token GT        /* > */
%token GTE       /* >= */
// %token OPT_TYPE  /* ? */
%token NEQ       /* != */
%token EQEQ      /* == */
%token AND       /* and */
%token OR        /* or */
%token NOT       /* not */
%token LET       /* let */
%token NEW       /* new */
%token UNIQUE MOVE MUT
%token CONST     /* const */
%token SHARED    /* shared */
%token TYPE      /* type */
%token TVOID     /* void */
%token TCHAR     /* char */
/* integer tokens */
%token Ti8
%token Ti16
%token Ti32
%token Ti64
%token Ti128
%token Tu8
%token Tu16
%token Tu32
%token Tu64
%token Tu128
/* floating point tokens */
%token Tf32
%token Tf64
%token TSTRING   /* string */
%token TBOOL     /* bool */
%token FUN       /* fun */
%token REQUIRES ENSURES ASSERT
%token PURE
%token INLINE    /* inline */
%token IF        /* if */
%token IN        /* in */
%token ELSE      /* else */
%token FOR       /* for */
%token BY        /* by */
%token WHILE     /* while */
%token BREAK     /* break */
%token CONT      /* continue */
%token RETURN    /* return */
// %token STATIC    /* static */
%token TRUE      /* true */
%token FALSE     /* false */
// %token WHERE     /* where */
%token IMPORT EXPORT FROM ENABLE
%token INTERFACE
%token CLASS     /* class */
%token FREE       /* free */
%token IMPLS     /* impl */
// %token GLOBAL    /* global */
%token QMARK     /* ? */
%token AS        /* as */
%token FN        /* fn */
// %token LAMBDA    /* lambda */

// %right EQUAL PLUEQ MINEQ TIMEQ DIVEQ ATEQ POWEQ
/* Dots extend a qualified cast type; project from a cast with parentheses. */
%nonassoc QUALIFIED_NAME_END
%nonassoc DOT
%right QMARK COLON
%left OR
%left AND
%left XOR
%nonassoc TYPE_NOT

%left EQEQ NEQ
%left LT LTE GT GTE

%left BOR
%left CARET
%left AMP

%left PLUS MINUS
%left MULT DIV MOD LTLT GTGT GTGTGT
%right POW

// %nonassoc TILDE

%left AT
// %left DOT
// %left RANGE RANGE_INCL
// %right THIN_ARROW
// %nonassoc LOW
// %nonassoc NOT

%start program

(* declare the important top-level symbol types for menhir/ocamlyacc; you usually
   get menhir's type inference via dune/--infer. *)
%type <Ast.program> program
%type <Ast.exp Ast.node> exp
%type <Ast.stmt Ast.node> stmt
%type <Ast.block> block
%type <Ast.ty> ty

%%

(* -----------------------
   Top-level
   ----------------------- *)

tdecl_body:
  | a=alias_decl { { elt = { declaration = TypeAlias a; export_loc = None }; loc = a.loc } }
  | g=gdecl { { elt = { declaration = Global g; export_loc = None }; loc = g.loc } }
  | f=fdecl { { elt = { declaration = Function f; export_loc = None }; loc = f.loc } }
  | c=cdecl { { elt = { declaration = Class c; export_loc = None }; loc = c.loc } }
  | p=pdecl { { elt = { declaration = Prototype p; export_loc = None }; loc = p.loc } }
  | i=idecl { { elt = { declaration = Interface i; export_loc = None }; loc = i.loc } }

tdecl:
  | d=tdecl_body { d }
  | EXPORT d=tdecl_body
      { loc $startpos $endpos
          { d.elt with export_loc = Some (Range.mk_lex_range $startpos $endpos($1)) } }

alias_decl:
  | TYPE name=IDENT EQUAL rhs=alias_target SEMI
      { let target, refinement = rhs in
        loc $startpos $endpos
          { aname = loc $startpos(name) $endpos(name) name; target; refinement } }

alias_target:
  | t=alias_expr { t, None }
  | LBRACE name=IDENT COLON t=ty BOR predicate=exp RBRACE
      { let binder = loc $startpos(name) $endpos(name) name in
        loc $startpos(t) $endpos(t) (AliasType t),
        Some (loc $startpos $endpos (refinement binder predicate)) }

/* Parentheses around ordinary types belong to ty, including function and
   tuple aliases. Only compositions need a separate grouping production. */
alias_expr:
  | t=ty { loc $startpos $endpos (AliasType t) }
  | c=composition { c }

composition:
  | NOT a=alias_expr %prec TYPE_NOT { loc $startpos $endpos (AliasNot a) }
  | l=alias_expr AND r=alias_expr { loc $startpos $endpos (AliasBinary (TypeAnd, l, r)) }
  | l=alias_expr OR r=alias_expr  { loc $startpos $endpos (AliasBinary (TypeOr, l, r)) }
  | l=alias_expr XOR r=alias_expr { loc $startpos $endpos (AliasBinary (TypeXor, l, r)) }
  | LPAREN c=composition RPAREN { loc $startpos $endpos c.elt }

qualified_name:
  | name=IDENT %prec QUALIFIED_NAME_END
      { unqualified_name (loc $startpos $endpos name) }
  | head=IDENT DOT rest=qualified_name
      { loc $startpos $endpos
          { qualifiers = (loc $startpos(head) $endpos(head) head) :: rest.elt.qualifiers;
            name = rest.elt.name } }

import_decl:
  | IMPORT path=qualified_name SEMI
      { loc $startpos $endpos { path; selection = Module_import None } }
  | IMPORT path=qualified_name AS alias=IDENT SEMI
      { loc $startpos $endpos
          { path; selection = Module_import (Some (loc $startpos(alias) $endpos(alias) alias)) } }
  | IMPORT names=import_names FROM path=qualified_name SEMI
      { loc $startpos $endpos { path; selection = Named_import names } }

import_names:
  | name=IDENT
      { [loc $startpos(name) $endpos(name) name] }
  | name=IDENT COMMA
      { [loc $startpos(name) $endpos(name) name] }
  | name=IDENT COMMA rest=import_names
      { (loc $startpos(name) $endpos(name) name) :: rest }

directive:
  | import=import_decl { { elt = Import import.elt; loc = import.loc } }
  | ENABLE target=IDENT SEMI
      { match target with
        | "cuda" -> loc $startpos $endpos Enable_cuda
        | _ -> raise (Unknown_enable_target (loc $startpos(target) $endpos(target) target)) }

program:
  | directives=list(directive) decls=list(tdecl) EOF
      { Prog (directives, decls) }

(* -----------------------
   Function, Prototype, & Class decls
   ----------------------- *)

annotation:
  | AT id=IDENT args=annotation_args?
      {
        let id_node =
          loc ($startpos(id)) ($endpos(id)) id
        in
        (id_node, args)
      }

annotation_args:
  | LPAREN l=separated_list(COMMA, exp) RPAREN { Positional_args l }
  | LPAREN l=separated_nonempty_list(COMMA, transfer_list) RPAREN { Transfer_args l }

transfer_list:
  | name=transfer_key EQUAL LBRACKET params=separated_list(COMMA, transfer_parameter) RBRACKET
      { (name, params) }

transfer_key:
  | IN { loc $startpos $endpos "in" }
  | name=IDENT { loc $startpos $endpos name }

transfer_parameter:
  | name=IDENT { loc $startpos $endpos name }

fdecl_list:
  | /* empty */ { [] }
  | hd=fdecl tl=fdecl_list { hd :: tl }

contract:
  | pre=option(clauses(REQUIRES)) post=option(clauses(ENSURES))
      { { requires = Option.value ~default:[] pre; ensures = Option.value ~default:[] post } }

clauses(keyword):
  | keyword LBRACE xs=conditions RBRACE { xs }

conditions:
  | e=exp { [e] }
  | e=exp COMMA { [e] }
  | e=exp COMMA rest=conditions { e :: rest }

function_name:
  | name=IDENT { name }
  | FROM { "from" }

fdecl:
  | annotations=list(annotation) pure=boption(PURE) FUN fname=function_name type_params=type_params LPAREN args=arg_list RPAREN frtyp=ret_ty_spec contract=contract body=block
      { bind_fdecl_params (loc $symbolstartpos $endpos { type_params; annotations; pure; contract; frtyp; fname; args; body; inline = false }) }
  | annotations=list(annotation) INLINE pure=boption(PURE) FUN fname=function_name type_params=type_params LPAREN args=arg_list RPAREN frtyp=ret_ty_spec contract=contract body=block
      { bind_fdecl_params (loc $symbolstartpos $endpos { type_params; annotations; pure; contract; frtyp; fname; args; body; inline = true }) }

type_param:
  | i=IDENT bound=option(type_param_bound) { { pname = loc $startpos(i) $endpos(i) i; bound } }

type_param_bound:
  | IMPLS t=class_type { loc $startpos(t) $endpos(t) (TRef t.elt) }

type_params:
  | { [] }
  | LT params=separated_nonempty_list(COMMA, type_param) GT { params }

pdecl:
  | annotations=list(annotation) pure=boption(PURE) FUN fname=function_name type_params=type_params LPAREN args=arg_list RPAREN frtyp=ret_ty_spec contract=contract SEMI
      { bind_proto_params (loc $symbolstartpos $endpos { type_params; annotations; pure; contract; frtyp; fname; args }) }

cdecl:
  | annotations=list(annotation) CLASS cname=IDENT cparams=type_params impls=impls_spec LBRACE fields=field_list methods=fdecl_list RBRACE
      { (loc $symbolstartpos $endpos { annotations; cname; cparams; impls; fields; methods } |> map_cdecl_types (bind_type_params cparams)) }

idecl:
  | INTERFACE iname=IDENT iparams=type_params LBRACE fields=list(ifield) protos=list(pdecl) RBRACE
      { loc $startpos $endpos { iname; iparams; protos; fields }
        |> map_idecl_types (bind_type_params iparams) }

ifield:
  | LET fieldName=IDENT ftyp=ty_spec SEMI
      { loc $startpos $endpos { fieldName; ftyp; fconst = false } }
  | CONST fieldName=IDENT ftyp=ty_spec SEMI
      { loc $startpos $endpos { fieldName; ftyp; fconst = true } }

impls_spec:
  | IMPLS ids=separated_nonempty_list(COMMA, class_type)
      { List.map (fun n -> { n with elt = TRef n.elt }) ids }
  | { [] }

field_list:
  | /* empty */ { [] }
  | hd=field tl=field_list { hd :: tl }

field:
  | CONST id=IDENT t=ty_spec SEMI
      { loc $startpos $endpos (id, Some t, None, true) }
  | v=ordinary_vdecl SEMI
    { (loc $startpos $endpos v )}

(* -----------------------
   arguments (function parameters)
   ----------------------- *)

arg:
  | i=IDENT t=ty_spec { (t, i) }

arg_list:
  | l=separated_list(COMMA, arg) { l }

(* -----------------------
   Types
   ----------------------- *)

borrow_prefix:
  | AMP { ReadOnly }
  | AMP MUT { Mutable }

ty:
  | kind=borrow_prefix t=ty { TBorrow (kind, t) }
  | ti=int_ty { TInt ti }
  | r=ref_ty {
      match r with
      | RGeneric (name, args) when unqualified_id name = Some "Unique" ->
          (match args with
          | [ty] -> TUnique ty
          | _ -> raise (ParserError ($startpos, "Unique expects one type argument.")))
      | _ -> TRef r
    }
  | tf=float_ty  { TFloat tf }
  | TBOOL   { TBool }
  | LPAREN t=ty RPAREN { t }
  | LPAREN first=ty COMMA rest=separated_nonempty_list(COMMA, ty) RPAREN
      { TTuple (first :: rest) }
  | LPAREN RPAREN THIN_ARROW rty=ret_ty
    { TRef (RFun ([], rty)) }
  | LPAREN arg_ty=ty RPAREN THIN_ARROW rty=ret_ty
    { TRef (RFun ([arg_ty], rty)) }
  | LPAREN first=ty COMMA rest=separated_nonempty_list(COMMA, ty) RPAREN THIN_ARROW rty=ret_ty
    { TRef (RFun (first :: rest, rty)) }
  // | t=ty OPT_TYPE { TOpt t }

int_ty:
  | Ti8 { TSigned Ti8 }
  | Ti16 { TSigned Ti16 }
  | Ti32 { TSigned Ti32 }
  | Ti64 { TSigned Ti64 }
  | Ti128 { TSigned Ti128 }
  | Tu8 { TUnsigned Tu8 }
  | TCHAR { TUnsigned Tu8 }
  | Tu16 { TUnsigned Tu16 }
  | Tu32 { TUnsigned Tu32 }
  | Tu64 { TUnsigned Tu64 }
  | Tu128 { TUnsigned Tu128 }

float_ty:
  | Tf32 { Tf32 }
  | Tf64 { Tf64 }

ret_ty:
  | TVOID  { RetVoid }
  | t=ty   { RetVal t }

ret_ty_spec:
  | ARROW frtyp=ret_ty { frtyp }
  | { RetVoid }

ref_ty:
  | TSTRING { RString }
  | cname=qualified_name %prec QUALIFIED_NAME_END { RClass cname }
  | LBRACKET t=ty SEMI sz=INT RBRACKET { RArray (t, sz) }
  | gname=qualified_name LT params=separated_nonempty_list(COMMA, ty) GT
    { RGeneric (gname, params) }

%inline bop:
  | op=launch_config_bop { op }
  | GTGTGT { Ashr }

/* The outer launch configuration reserves >>> as a delimiter. Parenthesized
   expressions use the full operator set, including >>>. */
%inline launch_config_bop:
  | PLUS  { Add }
  | MINUS { Sub }
  | MULT  { Mul }
  | DIV   { Div }
  | AT    { At }
  | MOD   { Mod }
  | POW   { Pow }
  | LT    { Lt }
  | LTE   { Lte }
  | LTLT  { Shl }
  | GTGT  { Lshr }
  | GT    { Gt }
  | GTE   { Gte }
  | NEQ   { Neq }
  | EQEQ  { Eqeq }
  | AND   { And }
  | OR    { Or }
  | XOR   { Xor }
  | CARET { BXor }
  | AMP   { BAnd }
  | BOR   { BOr }

%inline uop:
  | MINUS { Neg }
  | NOT   { Not }
  | TILDE { BNeg }

%inline aop:
  | EQUAL { Eq }
  | PLUEQ { PluEq }
  | MINEQ { MinEq }
  | TIMEQ { TimEq }
  | DIVEQ { DivEq }
  | MODEQ { ModEq }
  | ATEQ  { AtEq }
  | POWEQ { PowEq }
  | LTLTEQ { ShlEq }
  | GTGTEQ { LShrEq }
  | GTGTGTEQ { AShrEq }
  | CARETEQ { BXorEq }
  | AMPEQ { BAndEq }
  | BOREQ { BOrEq }

%inline ty_spec:
  | COLON t=ty { t }

(* -----------------------
   Expressions
   -----------------------
   structure:
     exp    -> left-recursive binary ops | unary
     unary  -> uop unary | postfix
     postfix-> primary { ( index | call | cast )* }
   This removes the ambiguity between calls/indexing and "reduce to primary vs shift to parse call".
   ----------------------- *)

exp:
  | e=expression(bop) { e }

expression(op):
  | cond=expression(op) QMARK when_true=expression(op) COLON when_false=expression(op)
      { loc $startpos $endpos @@ Conditional (cond, when_true, when_false) }
  | e1=expression(op) b=op e2=expression(op)
      { loc $startpos $endpos @@ Bop (b, e1, e2) }
  | u=unary
      { u }

unary:
  | kind=borrow_prefix source=lhs
      { loc $startpos $endpos (Borrow (kind, source)) }
  | MOVE source=lhs
      { loc $startpos $endpos (Move source) }
  | u=uop e=unary
      { loc $startpos $endpos @@ Uop (u, e) }
  | p=postfix
      { p }

(* primary forms (literals, ids, arrays, grouped) *)
class_type:
  | name=qualified_name { loc $startpos $endpos (RClass name) }
  | name=qualified_name LT args=separated_nonempty_list(COMMA, ty) GT
      { loc $startpos $endpos (RGeneric (name, args)) }

primary:
  | TRUE                            { loc $startpos $endpos @@ Bool true }
  | FALSE                           { loc $startpos $endpos @@ Bool false }
  | NULL                            { loc $startpos $endpos @@ Null }
  | i=INT                           { loc $startpos $endpos @@ Int i }
  | c=CHAR                          { loc $startpos $endpos @@ Char c }
  | f=FLOAT                         { loc $startpos $endpos @@ Float f }
  | s=STRING                        { loc $startpos $endpos @@ Str s }
  | id=function_name                { loc $startpos $endpos @@ Id id }
  | LBRACKET elems=separated_list(COMMA, exp) RBRACKET
      { loc $startpos $endpos @@ Array (elems, false) }
  | LPAREN e=exp RPAREN             { e }
  | LPAREN first=exp COMMA rest=separated_nonempty_list(COMMA, exp) RPAREN
      { loc $startpos $endpos (Tuple (first :: rest)) }
  | NEW value=heap_init { loc $startpos $endpos value }
  | UNIQUE value=heap_init
      { loc $startpos $endpos (Unique (loc $startpos(value) $endpos(value) value)) }

heap_init:
  | LBRACKET elems=separated_list(COMMA, exp) RBRACKET { Array (elems, true) }
  | cid=class_type LBRACE fields=separated_list(COMMA, field_init) RBRACE
      { ObjInit (cid, fields) }

field_init:
  | fname=IDENT EQUAL e=exp
      {
        let fname_node = { elt = fname; loc = Range.mk_lex_range $startpos(fname) $endpos(fname) } in
        (fname_node, e)
      }

(* postfix: left-recursive so calls & indexes chain without ambiguity *)
postfix:
  | p=primary                                      { p }
  | p=postfix LBRACKET i=exp RBRACKET
      { loc $startpos $endpos @@ Index (p, i) }
  | p=postfix LPAREN args=separated_list(COMMA, exp) RPAREN
      { loc $startpos $endpos @@ Call (p, args) }
  | launch=kernel_launch
      { loc $startpos $endpos (Launch launch) }
  // | cid=IDENT COLCOL fname=IDENT LPAREN args=separated_list(COMMA, exp) RPAREN
  //     { 
  //       let cid_node = { elt = cid; loc = Range.mk_lex_range $startpos(cid) $endpos(cid) } in
  //       let fname_node = { elt = fname; loc = Range.mk_lex_range $startpos(fname) $endpos(fname) } in
  //       loc $startpos $endpos @@ StaticCall (cid_node, fname_node, args)
  //     }
  | p=postfix AS t=ty
      { loc $startpos $endpos @@ Cast (p, t) }
  | p=postfix DOT i=function_name
      { loc $startpos $endpos @@ Proj (p, i) }
  | l=lambda { l }

kernel_launch:
  | callee=postfix LAUNCH_OPEN configuration=separated_list(COMMA, expression(launch_config_bop)) GTGTGT
    LPAREN arguments=separated_list(COMMA, exp) RPAREN
      { { callee; configuration; arguments } }

(* -----------------------
   LHS (for assignments)
   ----------------------- *)
lhs:
  | id=IDENT                        { loc $startpos $endpos @@ Id id }
  | p=postfix DOT i=IDENT 
      { loc $startpos $endpos @@ Proj (p, i) }
  | e=postfix LBRACKET i=exp RBRACKET
      { loc $startpos $endpos @@ Index (e, i) }

(* -----------------------
   variable decls / vdecl
   ----------------------- *)
gdecl:
  | v=vdecl SEMI
      { loc $startpos $endpos v }

vdecl:
  | v=ordinary_vdecl { Ordinary v }
  | SHARED id=IDENT COLON t=ty
      { Block_shared (loc $startpos(id) $endpos(id) id,
                      loc $startpos(t) $endpos(t) t) }

ordinary_vdecl:
  | LET id=IDENT t=ty_spec? EQUAL init=exp
      { (id, t, Some init, false) }
  | LET id=IDENT t=ty_spec?
      { (id, t, None, false) }
  | CONST id=IDENT t=ty_spec? EQUAL init=exp
      { (id, t, Some init, true) }
  
scope: 
  | LBRACKET scope=separated_list(COMMA, exp) RBRACKET { scope }

lambda:
  | FN scope=scope? LPAREN args=lambda_args RPAREN r=lambda_ret body=block
      {
        match r with
        | None ->
            (* untyped lambda: all args must be untyped *)
            let ids =
              List.map
                (fun (i, t) ->
                  match t with
                  | None -> i
                  | Some _ ->
                      let args_start = $startpos(args) in 
                      raise (ParserError (args_start, "Untyped lambda does not allow typed args")))
                args in
            let s = match scope with Some s' -> s' | None -> []
            in
            loc $startpos $endpos @@ 
            Lambda (s, ids, body)

        | Some rty ->
            (* typed lambda: all args must be typed *)
            let typed_args =
              List.map
                (fun (i, t) ->
                  match t with
                  | Some ty -> (i, ty)
                  | None ->
                      let args_end = $endpos(args) in 
                      raise (ParserError (args_end, "Missing type in typed lambda argument")))
                args in
            let s = match scope with Some s' -> s' | None -> []
            in
            loc $startpos $endpos @@
            TypedLambda (s, typed_args, rty, body)
      }

lambda_arg:
  | i=IDENT t=ty_spec? { (i, t) }

lambda_args:
  | l=separated_list(COMMA, lambda_arg) { l }

lambda_ret:
  | THIN_ARROW rty=ret_ty { Some rty }
  | { None }

// ldecl: 
//   | LAMBDA id=IDENT t=ty_spec? EQUAL l=lambda
//     { 
//         let i_start = $startpos(id) in 
//         let i_end   = $endpos(id) in 
//         let id_node = loc i_start i_end @@ id in
//         (id_node, (match t with Some ty -> Some ty | None -> None), l) 
//     }

(* -----------------------
   for-loop step (optional)
   ----------------------- *)
by_step:
  | BY step=exp { Some step }
  | { None }

(* -----------------------
   Statements
   ----------------------- *)

binding_pattern:
  | name=IDENT { loc $startpos $endpos (PBind name) }
  | p=tuple_pattern { p }

tuple_pattern:
  | LPAREN first=binding_pattern COMMA rest=separated_nonempty_list(COMMA, binding_pattern) RPAREN
      { loc $startpos $endpos (PTuple (first :: rest)) }

stmt:
  | ASSERT e=exp SEMI { loc $startpos $endpos (Assert e) }
  | LET p=tuple_pattern t=ty_spec? EQUAL init=exp SEMI
      { loc $startpos $endpos (Destructure (p, t, init, false)) }
  | CONST p=tuple_pattern t=ty_spec? EQUAL init=exp SEMI
      { loc $startpos $endpos (Destructure (p, t, init, true)) }
  | d=vdecl SEMI
      { loc $startpos $endpos @@ Decl(d) }
  | p=lhs a=aop e=exp SEMI
      { loc $startpos $endpos @@ Assn(p,a,e) }
  | cs=call_stmt
      { cs }
  | launch=kernel_launch SEMI
      { loc $startpos $endpos (SLaunch launch) }
  | ifs=if_stmt
      { ifs }
  | RETURN e=exp? SEMI
      { loc $startpos $endpos @@ Ret(e) }
  | WHILE e=exp b=block
      { loc $startpos $endpos @@ While(e, b) }
  | FOR binding=iterator_binding IN iterable=exp b=block
      { let kind, iter = binding in
        loc $startpos $endpos @@ ForEach(kind, iter, iterable, b) }
  | FOR iter=iterator IN over=range step=by_step b=block
      { loc $startpos $endpos @@ For(iter, over, step, b) }
  | CONT SEMI
      { loc $startpos $endpos @@ Continue }
  | BREAK SEMI
      { loc $startpos $endpos @@ Break }
  | FREE es=separated_list(COMMA, exp) SEMI
      { loc $startpos $endpos @@ Free(es) }

range: 
  | start=exp RANGE fin=exp
    { (start, fin, false) }
  | start=exp RANGE_INCL fin=exp 
    { (start, fin, true) }


(* call as a statement; we parse it separately to produce an SCall node.
   Because Calls are handled by postfix, we accept: postfix LPAREN args RPAREN SEMI  *)
call_stmt:
  | p=postfix LPAREN args=separated_list(COMMA, exp) RPAREN SEMI
      { loc $startpos $endpos @@ SCall (p, args) }

iterator:
  | i=IDENT { loc $startpos $endpos @@ i }

(* Inline so plain iteration and ranges can share the "for name in" prefix. *)
%inline iterator_binding:
  | i=iterator { (None, i) }
  | k=borrow_prefix i=iterator
      { (Some (loc $startpos(k) $endpos(k) k), i) }

block:
  | LBRACE stmts=list(stmt) RBRACE { stmts }

if_stmt:
  | IF e=exp b1=block b2=else_stmt
      { loc $startpos $endpos @@ If(e,b1,b2) }

else_stmt:
  | /* empty */       { [] }          (* no else -> empty block *)
  | ELSE b=block      { b }           (* else { ... } *)
  | ELSE ifs=if_stmt  { [ ifs ] }     (* else if ... -> else block with one stmt *)
