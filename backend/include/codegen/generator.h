#pragma once

#include "llvm/IR/IRBuilder.h"
#include "llvm/IR/LLVMContext.h"
#include "llvm/IR/Module.h"
#include "llvm/IR/Type.h"
#include "llvm/IR/Value.h"

#include <bridge/decl.h>
#include <bridge/exp.h>
#include <bridge/prog.h>
#include <bridge/stmt.h>
#include <codegen/decl.h>
#include <codegen/exp.h>
#include <codegen/lvalue.h>
#include <codegen/stmt.h>
#include <codegen/types.h>
#include <map>
#include <memory>
#include <optional>
#include <unordered_map>
#include <vector>

struct VariableStorage {
    llvm::Value* address;
    llvm::Type*  type;
};

struct Generator {
    llvm::LLVMContext* const           ctxt;
    std::unique_ptr<llvm::IRBuilder<>> builder;
    llvm::Module* const                mod;
    llvm::Constant* const              cudaImage;
    const llvm::DataLayout* const      cudaDataLayout;

    std::unordered_map<std::string, VariableStorage>       varEnv;
    std::unordered_map<std::string, llvm::GlobalVariable*> globalEnv;
    std::unordered_map<std::string, llvm::StructType*>     structTypes;
    std::unordered_map<std::string, const CDecl*>          classEnv;
    std::unordered_map<std::string, llvm::GlobalVariable*> cudaBufferLayouts;

    std::unordered_map<std::string, const InterfaceDecl*>                interfaceEnv;
    std::map<std::pair<std::string, std::string>, llvm::GlobalVariable*> interfaceTables;

    ExpToLLVisitor    expVisitor;
    StmtToLLVisitor   stmtVisitor;
    TypeToLLGenerator typeGen;
    DeclToLLVisitor   declVisitor;
    LValueCreator     lvalueCreator;

    std::vector<llvm::BasicBlock*> breakTargets;
    std::vector<llvm::BasicBlock*> continueTargets;

    llvm::FunctionType* codegenInterfaceMethodType(const Proto& proto);
    llvm::StructType*   interfaceTableType(const InterfaceDecl& decl);
    llvm::Value* interfaceTableEntry(llvm::Value* table, const InterfaceDecl& decl, unsigned section, unsigned slot);
    const InterfaceDecl& interfaceDecl(const Exp& receiver) const;
    unsigned             classFieldIndex(const CDecl& decl, const std::string& field) const;
    void                 codegenInterfaceTables(const Program& p);
    llvm::Value*         codegenInterfaceCall(const Exp& receiver, unsigned slot,
                                              const std::vector<std::unique_ptr<Exp>>& args);
    llvm::Value*         interfaceObject(llvm::Value* value);

    explicit Generator(llvm::Module& module, llvm::Constant* cudaImage = nullptr,
                       const llvm::DataLayout* cudaDataLayout = nullptr);
    Generator(const Generator&)            = delete;
    Generator& operator=(const Generator&) = delete;

    std::optional<VariableStorage> findVariableStorage(const std::string& id) const;
    llvm::GlobalVariable*          cudaBufferLayout(const Ty& type, llvm::StringRef location);

    llvm::Value* codegenExp(const Exp& e) { return std::visit(expVisitor, e.val); }

    llvm::Value* codegenStmt(const Stmt& s) { return std::visit(stmtVisitor, s.val); }

    llvm::Type* codegenType(const Ty& ty) { return typeGen.codegenTy(ty); }

    llvm::Type* codegenValueType(const Ty& ty) { return typeGen.codegenValueTy(ty); }

    llvm::Type* codegenRetType(const RetTy& ty) { return typeGen.codegenRetTy(ty); }

    void codegenFunctionProtos(const Program& p) {
        return declVisitor.codegenFunctionPrototypes(p.protos, p.functions);
    }

    void codegenFDecl(const FDecl& d) { return declVisitor.codegenFDecl(d); }

    void codegenCDecl(const CDecl& d) { return declVisitor.codegenCDecl(d); }

    llvm::GlobalVariable* allocateBlockShared(const Ty& ty, const llvm::Twine& name);

    const Ty& getExpTy(const Exp& e) { return expVisitor.getExpTy(e); }

    void codegenProgram(const Program& p);
};
