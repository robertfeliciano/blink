type id = string
type sint = Ti8 | Ti16 | Ti32 | Ti64 | Ti128 [@@deriving show]
type uint = Tu8 | Tu16 | Tu32 | Tu64 | Tu128 [@@deriving show]
type float_ty = Tf32 | Tf64 [@@deriving show]
type int_ty = TSigned of sint | TUnsigned of uint [@@deriving show]

type ty =
  | TBool
  | TInt of int_ty
  | TFloat of float_ty
  | TRef of ref_ty
  | TUnique of ty
  | TBorrow of Ast.borrow_kind * ty
  | TTuple of ty list

and ref_ty =
  | RString
  | RArray of ty * int
  | RClass of id
  | RFun of ty list * ret_ty
  | RInterface of id

and ret_ty = RetVoid | RetVal of ty

let gpu_builtin_type = function
  | Util.Gpu.Component _ -> TInt (TUnsigned Tu32)
  | Util.Gpu.Warp_size -> TInt (TSigned Ti32)

type unop = Neg | Not | BNeg [@@deriving show]

type binop =
  | Add
  | Sub
  | Mul
  | Div
  | At
  | Mod
  | Pow
  | Shl
  | Lshr
  | Ashr
  | Eqeq
  | Neq
  | Lt
  | Lte
  | Gt
  | Gte
  | And
  | Or
  | Xor
  | BXor
  | BAnd
  | BOr
[@@deriving show]

type aop =
  | Eq
  | PluEq
  | MinEq
  | TimEq
  | DivEq
  | AtEq
  | PowEq
  | ModEq
  | ShlEq
  | LShrEq
  | AShrEq
  | BXorEq
  | BAndEq
  | BOrEq
[@@deriving show]

let compound_operator : aop -> binop option = function
  | PluEq -> Some Add
  | MinEq -> Some Sub
  | TimEq -> Some Mul
  | DivEq -> Some Div
  | AtEq -> Some At
  | PowEq -> Some Pow
  | ModEq -> Some Mod
  | ShlEq -> Some Shl
  | LShrEq -> Some Lshr
  | AShrEq -> Some Ashr
  | BXorEq -> Some BXor
  | BAndEq -> Some BAnd
  | BOrEq -> Some BOr
  | Eq -> None

type exp =
  | Bool of bool
  | Int of Z.t * int_ty
  | Char of char
  | Float of float * float_ty
  | Str of string
  | Id of id * ty
  | OwnerRead of id * ty * Util.Range.t
  | Move of exp * Util.Range.t
  | Borrow of Ast.borrow_kind * exp * Util.Range.t
  | Gpu_builtin of Util.Gpu.builtin
  | Call of exp * exp list * ty list * ty * int option
  | Bop of binop * exp * exp * ty
  | Uop of unop * exp * ty
  | Index of exp * exp * ty * ty
    (* stores type of element produced by the index and the type of the array *)
  | Array of exp list * ty * bool (* array type [t x n], on_heap *)
  | Cast of exp * ty
  | Proj of
      exp * id * id * ty (* x.y -> Proj(x, "y", classname of x, type of x.y) *)
  | ObjInit of id * (id * exp) list
  | Lambda of
      exp list
      * (id * ty) list
      * ret_ty
      * block (* scope, args + types, ret type, body *)
  | Null of ref_ty
  | Conditional of exp * exp * exp * ty
  | InterfaceCast of exp * id * id
  | InterfaceMethod of exp * int * ty
  | InterfaceProj of exp * int * ty
  | Tuple of exp list * ty
  | TupleProj of exp * int * ty

and vdecl = id * ty * exp Util.Gpu.storage * bool
(* and ldecl = id * ref_ty * exp *)

and stmt =
  | Assn of exp * aop * exp * ty
  | Destructure of vdecl list
  | Decl of vdecl (* includes whether it was declared as constant or not *)
  | UniqueDecl of vdecl
  | Drop of exp list
  | Ret of exp option
  | SCall of
      exp
      * exp list
      * ty list
      * ret_ty (* includes return type of function just for mangling purposes *)
  | SLaunch of launch
  | If of exp * block * block
  | For of
      id
      * exp
      * exp
      * bool
      * exp
      * ty (* type of iterator, i.e. float, i32, u8, etc *)
      * block (* iterator, start, stop, incl, step, body *)
  | ForEach of Ast.borrow_kind Ast.node option * id * exp * ty * block
  | While of exp * block
  | Break
  | Continue
  | Free of exp list

and block = stmt list

and launch = {
  kernel : id;
  location : Util.Range.t;
  grid : launch_dimensions;
  block : launch_dimensions;
  arguments : exp list;
  argument_types : ty list;
  buffer_transfers : Util.Gpu.buffer_transfer option list;
}

and launch_dimensions = {
  (* Evaluate this scalar or tuple once, then read its axes in order. Grid
     and block are evaluated in that order before the kernel arguments. *)
  input : exp;
  axes : launch_axis * launch_axis * launch_axis;
}

and launch_axis =
  | Default_axis (* An omitted axis has size 1. *)
  | Fixed_axis of Z.t
  | Checked_axis of int_ty * Util.Range.t (* A positive u32 at launch time. *)

type annotation = id * exp list option

(* Each named clause keeps its declaration site. A reference includes all
   inherited clauses so a surrounding operator applies to the whole type. *)
type refinement = { alias : id; predicate : formula Ast.node }

and formula =
  | Predicate of id * exp
  | Reference of refinement list
  | Negate of formula Ast.node
  | Combine of Ast.composition_op * formula Ast.node * formula Ast.node

type refined_type = { name : id; base : int_ty; predicates : refinement list }

type signature = {
  contract : exp Ast.contract;
  inputs : (id * refined_type option) list;
  output : refined_type option;
}

let symbolic_scalar = function TInt _ | TBool -> true | _ -> false

(* Binding identities survive writes and distinguish shadowed locals. *)
type local = {
  uid : int;
  name : id;
  binding : ty * bool;
  refined : refined_type option;
}

type scoped_expression = { source : exp Ast.node; scope : (id * local) list }

(* Only verification needs source scopes and annotations. Keep these steps
   separate from the typed statements consumed by ownership and lowering. *)
type loop_condition = While_guard of scoped_expression | Iterate of local

(* An invocation and its expression share an identity. Arguments are
   evaluated once even when both pre- and postconditions refer to them. *)
type invocation = {
  call_id : int;
  callee : id;
  site : scoped_expression;
  arguments : exp Ast.node list;
  result : ret_ty;
}

type verification_step =
  | Assert of scoped_expression
  | Invoke of invocation
  | Post of id * signature * scoped_expression option Ast.node
  | Check of string * refined_type * scoped_expression
  | Bind of local * scoped_expression
  | Write of local * aop * scoped_expression
  | Branch of scoped_expression * verification_block * verification_block
  | Loop of verification_block * loop_condition * verification_block
  | Exit of [ `Return | `Break | `Continue ]

and verification_block = verification_step list

type verification_body = {
  current_function : (id * signature) option;
  signatures : (id, signature) Hashtbl.t;
  parameters : local list;
  steps : verification_block;
}

(* Preserve specialization diagnostics for checks on the concrete body. *)
type origin = { loc : Util.Range.t; name : string }

type fdecl = {
  origins : origin list;
  annotations : annotation list;
  execution_space : Util.Gpu.execution_space;
  frtyp : ret_ty;
  fname : id;
  args : (ty * id) list;
  body : block;
  inline : bool;
  pure : bool;
}

type field = { fieldName : id; ftyp : ty; init : exp }

type cdecl = {
  annotations : annotation list;
  cname : id;
  impls : id list;
  fields : field list;
  methods : fdecl list;
}

type proto = {
  annotations : annotation list;
  frtyp : ret_ty;
  fname : id;
  args : ty list;
}

type ifield = { fieldName : id; ftyp : ty; fconst : bool }
type idecl = { iname : id; protos : proto list; fields : ifield list }

type program =
  | Prog of
      Util.Optimization_level.t
      * fdecl list
      * cdecl list
      * proto list
      * vdecl list
      * idecl list
