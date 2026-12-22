#include <bridge/prog.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <codegen/gpu.h>
#include <codegen/native.h>
#include <exception>

namespace {

    value convert_gpu_programs(value device, value host, value cuda_cpu, value hip_cpu) {
        CAMLparam4(device, host, cuda_cpu, hip_cpu);
        CAMLlocal1(error);

        try {
            auto deviceProgram = convert_program(device);
            if (host == Val_unit) {
                emitGPUImages(deviceProgram, String_val(cuda_cpu), String_val(hip_cpu));
            } else {
                auto hostProgram = convert_program(host);
                emitGPUImages(deviceProgram, String_val(cuda_cpu), String_val(hip_cpu), &hostProgram);
            }
        } catch (const std::exception& e) {
            error = caml_copy_string(e.what());
        }

        // Raising to OCaml must happen after C++ exception unwinding is done.
        if (error != Val_unit)
            caml_failwith_value(error);
        CAMLreturn(Val_unit);
    }

} // namespace

extern "C" {
value convert_caml_ast(value p) {
    CAMLparam1(p);
    emitNativeIR(convert_program(p), "new_output.ll");
    CAMLreturn(Val_unit);
}

value convert_gpu_ast(value device, value cuda_cpu, value hip_cpu) {
    return convert_gpu_programs(device, Val_unit, cuda_cpu, hip_cpu);
}

value convert_gpu_executable(value device, value host, value cuda_cpu, value hip_cpu) {
    return convert_gpu_programs(device, host, cuda_cpu, hip_cpu);
}
}
