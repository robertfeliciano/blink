#include <bridge/prog.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <codegen/native.h>

extern "C" {
value convert_caml_ast(value p) {
    CAMLparam1(p);
    emitNativeIR(convert_program(p), "new_output.ll");
    CAMLreturn(Val_unit);
}
}
