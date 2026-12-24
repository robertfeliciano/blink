#include <codegen/generator.h>
#include <llvm/TargetParser/Triple.h>
#include <stdexcept>

Value* StmtToLLVisitor::operator()(const SharedDecl& declaration) {
    if (!llvm::Triple(gen.mod->getTargetTriple()).isNVPTX())
        throw std::runtime_error(declaration.location + ": Shared storage requires a CUDA device target.");

    constexpr unsigned sharedAddressSpace = 3;
    auto*              type               = gen.codegenType(declaration.ty);
    auto*              function           = gen.builder->GetInsertBlock()->getParent();
    auto*              storage =
        new llvm::GlobalVariable(*gen.mod, type, false, llvm::GlobalValue::InternalLinkage, llvm::UndefValue::get(type),
                                 function->getName() + ".shared." + declaration.id, nullptr,
                                 llvm::GlobalVariable::NotThreadLocal, sharedAddressSpace);
    storage->setAlignment(gen.mod->getDataLayout().getABITypeAlign(type));
    gen.varEnv[declaration.id] = {storage, type};
    return storage;
}
