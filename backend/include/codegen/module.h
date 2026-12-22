#pragma once

#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/Target/TargetMachine.h>
#include <memory>
#include <optional>
#include <string>

enum class BlinkOptimizationLevel;

struct TargetConfig {
    std::string                       triple;
    std::string                       cpu;
    std::string                       features;
    std::optional<llvm::Reloc::Model> relocationModel;
};

class CompilationModule {
    llvm::LLVMContext                    context;
    llvm::Module                         module;
    std::unique_ptr<llvm::TargetMachine> machine;

    void emit(llvm::raw_pwrite_stream& output, llvm::CodeGenFileType type);

  public:
    // The caller registers the requested LLVM target before creating the module.
    CompilationModule(llvm::StringRef name, const TargetConfig& target);

    llvm::Module&        ir() { return module; }
    llvm::TargetMachine& targetMachine() { return *machine; }

    void optimize(BlinkOptimizationLevel level);
    void writeIR(llvm::StringRef filename) const;
    void writeObject(llvm::raw_pwrite_stream& output);
    void writeAssembly(llvm::raw_pwrite_stream& output);
};
