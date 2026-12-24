#include <codegen/decl.h>
#include <codegen/generator.h>
#include <llvm/IR/DataLayout.h>
#include <llvm/IR/DerivedTypes.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/Verifier.h>

void DeclToLLVisitor::codegenFunctionProto(const FDecl& fn) {
    std::vector<llvm::Type*> argTys;
    for (auto& arg : fn.args)
        argTys.push_back(gen.typeGen.codegenValueTy(arg.first));
    llvm::Type* llRetTy = gen.typeGen.codegenValueRetTy(fn.frtyp);

    llvm::FunctionType* ftyp = llvm::FunctionType::get(llRetTy, argTys, false);

    // bool C_fun = (std::find(p.annotations.begin(), p.annotations.end(), "C") != p.annotations.end());

    llvm::GlobalValue::LinkageTypes linkage = llvm::Function::InternalLinkage;

    if (fn.fname == "main")
        linkage = llvm::Function::ExternalLinkage;

    llvm::Function* llfn = llvm::Function::Create(ftyp, linkage, fn.fname, gen.mod);
    if (fn.isInline)
        llfn->addFnAttr(llvm::Attribute::AlwaysInline);

    unsigned idx = 0;
    for (auto& arg : llfn->args()) {
        arg.setName(fn.args[idx].second);
        idx++;
    }
}

void DeclToLLVisitor::codegenProto(const Proto& p) {
    std::vector<llvm::Type*> argTys;
    for (auto& argTy : p.args)
        argTys.push_back(gen.typeGen.codegenValueTy(argTy));
    llvm::Type* llRetTy = gen.typeGen.codegenValueRetTy(p.frtyp);

    bool C_fun = (std::find(p.annotations.begin(), p.annotations.end(), "C") != p.annotations.end());

    llvm::GlobalValue::LinkageTypes linkage = llvm::Function::InternalLinkage;

    if (C_fun)
        linkage = llvm::Function::ExternalLinkage;

    llvm::FunctionType* ftyp = llvm::FunctionType::get(llRetTy, argTys, false);

    llvm::Function* llfn = llvm::Function::Create(ftyp, linkage, p.fname, gen.mod);
}

void DeclToLLVisitor::codegenFunctionPrototypes(const std::vector<Proto>& ps, const std::vector<FDecl>& fns) {
    for (auto& proto : ps) {
        codegenProto(proto);
    }
    for (auto& decl : fns) {
        codegenFunctionProto(decl);
    }
}

void DeclToLLVisitor::codegenFDecl(const FDecl& f) {
    llvm::Function*   llFun      = gen.mod->getFunction(f.fname);
    llvm::BasicBlock* entryBlock = llvm::BasicBlock::Create(*gen.ctxt, f.fname + "_entry", llFun);

    gen.builder->SetInsertPoint(entryBlock);

    gen.varEnv.clear();
    for (auto& arg : llFun->args()) {
        int argNum = arg.getArgNo();

        std::string argName = f.args[argNum].second;
        llvm::Type* argType = llFun->getFunctionType()->getParamType(argNum);
        auto*       slot    = gen.builder->CreateAlloca(argType, nullptr, llvm::Twine(argName));
        gen.varEnv[argName] = {slot, argType};
        gen.builder->CreateStore(&arg, slot);
    }

    for (auto& stmtNode : f.body) {
        gen.codegenStmt(*stmtNode);
    }
    if (llFun->getReturnType()->isVoidTy() && gen.builder->GetInsertBlock()->getTerminator() == nullptr)
        gen.builder->CreateRetVoid();

    llvm::verifyFunction(*llFun);
}

void DeclToLLVisitor::codegenGDecl(const VDecl& d) {
    if (gen.globalEnv.find(d.id) != gen.globalEnv.end())
        return;
    if (std::holds_alternative<BlockShared>(d.storage)) {
        gen.globalEnv.emplace(d.id, gen.allocateBlockShared(d.ty, d.id));
        return;
    }
    if (!initializingGlobals.insert(d.id).second) {
        throw std::runtime_error("Cyclic global initializer: " + d.id);
    }
    llvm::Type*     type        = gen.codegenType(d.ty);
    llvm::Constant* initializer = gen.expVisitor.codegenConstant(*std::get<std::unique_ptr<Exp>>(d.storage));
    if (initializer->getType() != type) {
        throw std::runtime_error("Global initializer type mismatch: " + d.id);
    }
    auto* global =
        new llvm::GlobalVariable(*gen.mod, type, d.is_const, llvm::GlobalValue::InternalLinkage, initializer, d.id);
    gen.globalEnv.emplace(d.id, global);
    initializingGlobals.erase(d.id);
}

void DeclToLLVisitor::codegenGlobals(const std::vector<VDecl>& globals) {
    globalDeclarations.clear();
    initializingGlobals.clear();
    for (const auto& decl : globals) {
        globalDeclarations.emplace(decl.id, &decl);
    }
    for (const auto& decl : globals) {
        codegenGDecl(decl);
    }
    globalDeclarations.clear();
}

llvm::Constant* DeclToLLVisitor::codegenGlobalInitializer(const std::string& id) {
    auto decl = globalDeclarations.find(id);
    if (decl == globalDeclarations.end()) {
        throw std::runtime_error("Unknown global in constant initializer: " + id);
    }
    if (!decl->second->is_const || std::holds_alternative<BlockShared>(decl->second->storage)) {
        throw std::runtime_error("Expected an initialized constant global: " + id);
    }
    codegenGDecl(*decl->second);
    // Reuse the static value, including the exact backing pointer of string constants.
    return gen.globalEnv.at(id)->getInitializer();
}

void DeclToLLVisitor::codegenCDecl(const CDecl& cd) {
    std::vector<llvm::Type*> llvmFields;
    llvmFields.reserve(cd.fields.size());

    for (auto& fld : cd.fields) {
        llvmFields.push_back(gen.typeGen.codegenValueTy(fld.ftyp));
    }

    llvm::StructType* st = llvm::StructType::create(*gen.ctxt, cd.cname);

    st->setBody(llvmFields, /*isPacked=*/false);

    gen.structTypes[cd.cname] = st;
    gen.classEnv[cd.cname]    = &cd;
}
