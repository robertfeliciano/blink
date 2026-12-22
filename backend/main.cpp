#include <bridge/prog.h>
#include <caml/alloc.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <codegen/gpu.h>
#include <codegen/native.h>
#include <exception>

namespace {

    value convert_native_program(value program, bool link) {
        CAMLparam1(program);
        CAMLlocal1(error);

        try {
            auto nativeProgram = convert_program(program);
            if (link)
                emitNativeExecutable(nativeProgram, "new_output.o");
            else
                emitNativeIR(nativeProgram, "new_output.ll");
        } catch (const std::exception& e) {
            error = caml_copy_string(e.what());
        }

        if (error != Val_unit)
            caml_failwith_value(error);
        CAMLreturn(Val_unit);
    }

    value convert_gpu_programs(value device, value host, value cuda_cpu, value hip_cpu, value link) {
        CAMLparam5(device, host, cuda_cpu, hip_cpu, link);
        CAMLlocal1(error);

        try {
            auto deviceProgram = convert_program(device);
            if (host == Val_unit) {
                emitGPUImages(deviceProgram, String_val(cuda_cpu), String_val(hip_cpu));
            } else {
                auto hostProgram = convert_program(host);
                emitGPUImages(deviceProgram, String_val(cuda_cpu), String_val(hip_cpu), &hostProgram, Bool_val(link));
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
    return convert_native_program(p, false);
}

value convert_native_executable(value p) {
    return convert_native_program(p, true);
}

value convert_gpu_ast(value device, value cuda_cpu, value hip_cpu) {
    return convert_gpu_programs(device, Val_unit, cuda_cpu, hip_cpu, Val_false);
}

value convert_gpu_executable(value device, value host, value cuda_cpu, value hip_cpu, value link) {
    return convert_gpu_programs(device, host, cuda_cpu, hip_cpu, link);
}
}
