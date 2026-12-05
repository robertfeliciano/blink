#include <bridge/prog.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <codegen/gpu.h>
#include <codegen/native.h>
#include <exception>

extern "C" {
value convert_caml_ast(value p) {
    CAMLparam1(p);
    emitNativeIR(convert_program(p), "new_output.ll");
    CAMLreturn(Val_unit);
}

value convert_gpu_ast(value p, value cuda_cpu, value hip_cpu) {
    CAMLparam3(p, cuda_cpu, hip_cpu);
    CAMLlocal1(error);

    try {
        emitGPUImages(convert_program(p), String_val(cuda_cpu), String_val(hip_cpu));
    } catch (const std::exception& e) {
        error = caml_copy_string(e.what());
    }

    // Raising to OCaml must happen after C++ exception unwinding is done.
    if (error != Val_unit)
        caml_failwith_value(error);
    CAMLreturn(Val_unit);
}
}
