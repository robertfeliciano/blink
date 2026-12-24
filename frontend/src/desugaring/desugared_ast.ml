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
  | TTuple of ty list

and ref_ty =
  | RString
  | RArray of ty * int
  | RClass of id
  | RFun of ty list * ret_ty
  | RPtr of ty
  | RInterface of id

and ret_ty = RetVoid | RetVal of ty

type unop = Neg | Not | BNeg [@@deriving show]

type binop =
  | Add
  | Sub
  | Mul
  | Div
  | At
  | Mod
  | Pow
  | Eqeq
  | Neq
  | Lt
  | Lte
  | Gt
  | Gte
  | And
  | Or
  | Shl
  | Lshr
  | Ashr
  | Xor
  | BXor
  | BAnd
  | BOr
[@@deriving show]

type exp =
  | Bool of bool
  | Int of string * int_ty (* converting to string to work easier in C++ *)
  | Float of float * float_ty
  | Str of string
  | Id of id * ty
  | Call of id * exp list * ty
  | Bop of binop * exp * exp * ty
  | Uop of unop * exp * ty
  | Index of exp * exp * ty
  | Array of exp list * ty * bool (* elements, array type, on_heap *)
  | Cast of exp * ty
  | Proj of exp * id * ty
  | ObjInit of id * (id * exp) list
  | Lambda of (id * ty) list * (id * ty) list * ret_ty * block
  | Null of ty
  | Conditional of exp * (block * exp) * (block * exp) * ty
  | InterfaceCast of exp * id * id
  | InterfaceCall of exp * int * exp list * ty
  | InterfaceProj of exp * int * ty
  | Tuple of exp list * ty
  | TupleProj of exp * int * ty
  | Gpu_builtin of Util.Gpu.builtin * ty

and vdecl = id * ty * exp Util.Gpu.storage * bool

and stmt =
  | Assn of exp * exp * ty
  | Decl of vdecl (* includes whether it was declared as constant or not *)
  | Ret of exp option
  | SCall of id * exp list
  | If of exp * block * block
  | While of exp * block
  | Free of exp list
  | Break
  | Continue
  | InterfaceSCall of exp * int * exp list * ret_ty
  | GpuLaunch of
      id
      * string
      * launch_dimensions
      * launch_dimensions
      * (exp * ty * Util.Gpu.buffer_transfer option) list

and launch_dimensions = exp * launch_axis list

and launch_axis =
  | Default_axis
  | Fixed_axis of string
  | Checked_axis of int_ty * string

and block = stmt list

type fdecl = {
  frtyp : ret_ty;
  fname : id;
  args : (ty * id) list;
  body : block;
  annotations : id list;
  inline : bool;
}

type proto = {
  annotations : id list;
  frtyp : ret_ty;
  fname : id;
  args : ty list;
}

type ifield = { fieldName : id; ftyp : ty; fconst : bool }
type idecl = { iname : id; protos : proto list; fields : ifield list }
type impl = { iname : id; methods : id list }

type field = {
  prelude : stmt list;
  fieldName : id;
  ftyp : ty;
  init : exp option;
}

type cdecl = {
  cname : id;
  fields : field list;
  annotations : id list;
  impls : impl list;
}

type program =
  | Prog of
      Util.Optimization_level.t
      * fdecl list
      * cdecl list
      * proto list
      * vdecl list
      * idecl list

let local_decl (name, ty, init, const) =
  Decl (name, ty, Util.Gpu.Initialized init, const)
[@@boxed]

external convert_caml_ast : program -> unit = "convert_caml_ast"

external convert_gpu_ast : program -> string -> string -> unit
  = "convert_gpu_ast"

external convert_gpu_executable :
  device:program -> host:program -> cuda:string -> hip:string -> unit
  = "convert_gpu_executable"
