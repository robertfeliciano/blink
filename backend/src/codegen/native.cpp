#include <codegen/generator.h>
#include <codegen/module.h>
#include <codegen/native.h>
#include <llvm/IR/Function.h>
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

    void declareHostRuntime(llvm::Module& module) {
        auto& context  = module.getContext();
        auto* voidType = llvm::Type::getVoidTy(context);
        auto* exitType = llvm::FunctionType::get(voidType, {llvm::Type::getInt32Ty(context)}, false);
        auto* freeType = llvm::FunctionType::get(voidType, {llvm::PointerType::getUnqual(context)}, false);
        llvm::Function::Create(exitType, llvm::Function::ExternalLinkage, "exit", module);
        llvm::Function::Create(freeType, llvm::Function::ExternalLinkage, "free", module);
    }

} // namespace

void emitNativeIR(const Program& program, llvm::StringRef filename) {
    initializeNativeTarget();
    CompilationModule host("Module", {llvm::sys::getDefaultTargetTriple(), "generic", "", llvm::Reloc::PIC_});
    declareHostRuntime(host.ir());
    Generator(host.ir()).codegenProgram(program);
    host.optimize(program.optimizationLevel);
    host.writeIR(filename);
}
