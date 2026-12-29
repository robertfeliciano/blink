val check_program :
  Typing.Typed_ast.program -> (Typing.Typed_ast.program, Core.Error.t) result
(** Check ownership and insert cleanup once, after specialization and before
    desugaring or the check-only exit. *)
