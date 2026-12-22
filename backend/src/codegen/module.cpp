#include <bridge/prog.h>
#include <codegen/module.h>
#include <llvm/Config/llvm-config.h>
#include <llvm/IR/LegacyPassManager.h>
#include <llvm/MC/TargetRegistry.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/raw_ostream.h>
#include <stdexcept>

CompilationModule::CompilationModule(llvm::StringRef name, const TargetConfig& config) : module(name, context) {
    std::string         error;
    const llvm::Target* target = llvm::TargetRegistry::lookupTarget(config.triple, error);
    if (target == nullptr)
        throw std::runtime_error("Could not configure target " + config.triple + ": " + error);

    machine.reset(target->createTargetMachine(config.triple, config.cpu, config.features, llvm::TargetOptions{},
                                              config.relocationModel));
    if (machine == nullptr)
        throw std::runtime_error("Could not create target machine for " + config.triple);

    module.setTargetTriple(machine->getTargetTriple().str());
    module.setDataLayout(machine->createDataLayout());
}

void CompilationModule::optimize(BlinkOptimizationLevel level) {
    llvm::PassBuilder passBuilder(&targetMachine());

    llvm::LoopAnalysisManager     lam;
    llvm::FunctionAnalysisManager fam;
    llvm::CGSCCAnalysisManager    cgam;
    llvm::ModuleAnalysisManager   mam;

    passBuilder.registerModuleAnalyses(mam);
    passBuilder.registerCGSCCAnalyses(cgam);
    passBuilder.registerFunctionAnalyses(fam);
    passBuilder.registerLoopAnalyses(lam);
    passBuilder.crossRegisterProxies(lam, fam, cgam, mam);

    llvm::OptimizationLevel llvmLevel;
    switch (level) {
        case BlinkOptimizationLevel::O0:
            llvmLevel = llvm::OptimizationLevel::O0;
            break;
        case BlinkOptimizationLevel::O1:
            llvmLevel = llvm::OptimizationLevel::O1;
            break;
        case BlinkOptimizationLevel::O2:
            llvmLevel = llvm::OptimizationLevel::O2;
            break;
        case BlinkOptimizationLevel::O3:
            llvmLevel = llvm::OptimizationLevel::O3;
            break;
    }

    llvm::ModulePassManager passes = llvmLevel == llvm::OptimizationLevel::O0
                                         ? passBuilder.buildO0DefaultPipeline(llvmLevel)
                                         : passBuilder.buildPerModuleDefaultPipeline(llvmLevel);
    passes.run(module, mam);
}

void CompilationModule::writeIR(llvm::StringRef filename) const {
    std::error_code      error;
    llvm::raw_fd_ostream output(filename, error, llvm::sys::fs::OF_None);
    if (error)
        throw std::runtime_error("Could not open file " + filename.str() + ": " + error.message());

    module.print(output, nullptr);
}

void CompilationModule::emit(llvm::raw_pwrite_stream& output, llvm::CodeGenFileType type) {
    llvm::legacy::PassManager emitter;
    if (machine->addPassesToEmitFile(emitter, output, nullptr, type))
        throw std::runtime_error("LLVM cannot emit code for " + module.getTargetTriple());
    emitter.run(module);
}

void CompilationModule::writeObject(llvm::raw_pwrite_stream& output) {
#if LLVM_VERSION_MAJOR >= 18
    emit(output, llvm::CodeGenFileType::ObjectFile);
#else
    emit(output, llvm::CGFT_ObjectFile);
#endif
}

void CompilationModule::writeAssembly(llvm::raw_pwrite_stream& output) {
#if LLVM_VERSION_MAJOR >= 18
    emit(output, llvm::CodeGenFileType::AssemblyFile);
#else
    emit(output, llvm::CGFT_AssemblyFile);
#endif
}
