#pragma once

#include "llvm/IR/Value.h"

#include <bridge/exp.h>

using llvm::Value;

struct Generator;

class ExpToLLVisitor {
    Generator& gen;

    Value* allocateHeap(llvm::Type* type);

  public:
    explicit ExpToLLVisitor(Generator& g) : gen(g) {}

    llvm::Constant* codegenConstant(const Exp& e);

    Value* operator()(const EBool& e);
    Value* operator()(const EInt& e);
    Value* operator()(const EFloat& e);
    Value* operator()(const EStr& e);
    Value* operator()(const EId& e);
    Value* operator()(const ECall& e);
    Value* operator()(const EBop& e);
    Value* operator()(const EUop& e);
    Value* operator()(const EIndex& e);
    Value* operator()(const EArray& e);
    Value* operator()(const ECast& e);
    Value* operator()(const EProj& e);
    Value* operator()(const EObjInit& e);
    Value* operator()(const ENull& e);
    Value* operator()(const EConditional& e);

    Value* operator()(const EInterfaceCast& e);
    Value* operator()(const EInterfaceCall& e);
    Value* operator()(const EInterfaceProj& e);
    Value* operator()(const ETuple& e);
    Value* operator()(const ETupleProj& e);
    Value* operator()(const EGpuBuiltin& e);

    static const Ty& getExpTy(const Exp& exp) {
        return std::visit([](const auto& node) -> const Ty& { return node.ty; }, exp.val);
    };
};
