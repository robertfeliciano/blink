#include <codegen/generator.h>
#include <codegen/link.h>
#include <codegen/module.h>
#include <codegen/native.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/Verifier.h>
#include <llvm/Support/TargetSelect.h>
#include <llvm/TargetParser/Host.h>
#include <stdexcept>

namespace {

    void initializeNativeTarget() {
        // LLVM's target registry is shared by every compilation in this process.
        static const bool failed = llvm::InitializeNativeTarget();
        if (failed)
            throw std::runtime_error("Could not initialize the native LLVM target");
    }

    void initializeNativeObjectEmission() {
        static const bool failed = llvm::InitializeNativeTargetAsmPrinter() || llvm::InitializeNativeTargetAsmParser();
        if (failed)
            throw std::runtime_error("Could not initialize native object emission");
    }

    void declareHostRuntime(llvm::Module& module) {
        auto& context  = module.getContext();
        auto* voidType = llvm::Type::getVoidTy(context);
        auto* exitType = llvm::FunctionType::get(voidType, {llvm::Type::getInt32Ty(context)}, false);
        auto* freeType = llvm::FunctionType::get(voidType, {llvm::PointerType::getUnqual(context)}, false);
        llvm::Function::Create(exitType, llvm::Function::ExternalLinkage, "exit", module);
        llvm::Function::Create(freeType, llvm::Function::ExternalLinkage, "free", module);
    }

    void emitNative(const Program& program, llvm::StringRef filename, llvm::StringRef cudaPTX, bool executable) {
        initializeNativeTarget();
        CompilationModule host("Module", {llvm::sys::getDefaultTargetTriple(), "generic", "", llvm::Reloc::PIC_});
        declareHostRuntime(host.ir());
        llvm::IRBuilder<> builder(host.ir().getContext());
        auto*             cudaImage =
            cudaPTX.empty() ? nullptr : builder.CreateGlobalString(cudaPTX, "blink_cuda_ptx", 0, &host.ir());
        Generator(host.ir(), cudaImage).codegenProgram(program);
        if (cudaImage || executable) {
            std::string              diagnostics;
            llvm::raw_string_ostream errors(diagnostics);
            if (llvm::verifyModule(host.ir(), &errors))
                throw std::runtime_error("Invalid host LLVM IR: " + diagnostics);
        }
        host.optimize(program.optimizationLevel);
        if (executable) {
            initializeNativeObjectEmission();
            linkNativeExecutable(host, filename, cudaImage != nullptr);
        } else {
            host.writeIR(filename);
        }
    }

} // namespace

void emitNativeIR(const Program& program, llvm::StringRef filename, llvm::StringRef cudaPTX) {
    emitNative(program, filename, cudaPTX, false);
}

void emitNativeExecutable(const Program& program, llvm::StringRef filename, llvm::StringRef cudaPTX) {
    emitNative(program, filename, cudaPTX, true);
}
