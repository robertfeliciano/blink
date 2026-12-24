#include <codegen/generator.h>
#include <llvm/TargetParser/Triple.h>
#include <stdexcept>

llvm::GlobalVariable* Generator::allocateBlockShared(const Ty& ty, const llvm::Twine& name) {
    if (!llvm::Triple(mod->getTargetTriple()).isNVPTX())
        throw std::runtime_error("Block shared storage reached a non-CUDA target");

    constexpr unsigned sharedAddressSpace = 3;
    auto*              type               = codegenType(ty);
    auto*              storage =
        new llvm::GlobalVariable(*mod, type, false, llvm::GlobalValue::InternalLinkage, llvm::UndefValue::get(type),
                                 name, nullptr, llvm::GlobalVariable::NotThreadLocal, sharedAddressSpace);
    storage->setAlignment(mod->getDataLayout().getABITypeAlign(type));
    return storage;
}
