#include <codegen/exp.h>
#include <codegen/generator.h>
#include <cstdio>
#include <util/debug.h>

static llvm::StructType* tupleLiteralType(Generator& gen, const ETuple& tuple) {
    if (tuple.ty.tag != TyTag::TTuple || tuple.elements.size() != tuple.ty.elements.size())
        throw std::runtime_error("Tuple literal does not match its declared tuple type");
    return llvm::cast<llvm::StructType>(gen.typeGen.codegenValueTy(tuple.ty));
}

static void checkTupleElementType(llvm::StructType* type, unsigned index, Value* element) {
    if (!element || element->getType() != type->getElementType(index))
        throw std::runtime_error("Tuple element does not match its declared type");
}

llvm::Constant* ExpToLLVisitor::codegenConstant(const Exp& e) {
    return std::visit(
        [&](const auto& node) -> llvm::Constant* {
            using T = std::decay_t<decltype(node)>;
            if constexpr (std::is_same_v<T, EBool> || std::is_same_v<T, EInt> || std::is_same_v<T, EFloat> ||
                          std::is_same_v<T, EStr>) {
                return llvm::cast<llvm::Constant>((*this)(node));
            } else if constexpr (std::is_same_v<T, EId>) {
                return gen.declVisitor.codegenGlobalInitializer(node.id);
            } else if constexpr (std::is_same_v<T, ETuple>) {
                auto*                        type = tupleLiteralType(gen, node);
                std::vector<llvm::Constant*> elements;
                elements.reserve(node.elements.size());
                for (unsigned i = 0; i < node.elements.size(); ++i) {
                    auto* element = codegenConstant(*node.elements[i]);
                    checkTupleElementType(type, i, element);
                    elements.push_back(element);
                }
                return llvm::ConstantStruct::get(type, elements);
            } else {
                throw std::runtime_error("Global initializer must be a literal or constant global reference");
            }
        },
        e.val);
}

short getIntSize(const EInt& e) {
    if (e.int_ty->tag == IntTyTag::Unsigned) {
        switch (e.int_ty->uint) {
            case Uint::Tu8:
                return 8;
            case Uint::Tu16:
                return 16;
            case Uint::Tu32:
                return 32;
            case Uint::Tu64:
                return 64;
            case Uint::Tu128:
                return 128;
        }
    } else {
        switch (e.int_ty->sint) {
            case Sint::Ti8:
                return 8;
            case Sint::Ti16:
                return 16;
            case Sint::Ti32:
                return 32;
            case Sint::Ti64:
                return 64;
            case Sint::Ti128:
                return 128;
        }
    }
}

static llvm::APInt makeAPInt128(unsigned numBits, unsigned __int128 v) {
    uint64_t words[2] = {(uint64_t)v, (uint64_t)(v >> 64)};
    return llvm::APInt(numBits, 2, words);
}

static llvm::APInt makeAPSInt128(unsigned numBits, __int128 v) {
    uint64_t words[2] = {(uint64_t)v, (uint64_t)(v >> 64)};
    return llvm::APInt(numBits, 2, words);
}

Value* ExpToLLVisitor::operator()(const EInt& e) {
    short       int_sz = getIntSize(e);
    llvm::APInt ap;
    bool        isUnsigned = e.int_ty->tag == IntTyTag::Unsigned;

    if (int_sz < 128) {
        ap = llvm::APInt(int_sz, isUnsigned ? e.u : e.s);
    } else {
        ap = isUnsigned ? makeAPInt128(int_sz, e.u) : makeAPSInt128(int_sz, e.s);
    }

    return llvm::ConstantInt::get(*gen.ctxt, ap);
}

Value* ExpToLLVisitor::operator()(const EBool& e) {
    return llvm::ConstantInt::get(llvm::Type::getInt1Ty(*gen.ctxt), e.value);
}

Value* ExpToLLVisitor::operator()(const EId& e) {
    if (auto storage = gen.findVariableStorage(e.id)) {
        if (storage->type->isArrayTy())
            return gen.builder->CreatePointerCast(storage->address, gen.builder->getPtrTy(), e.id);
        return gen.builder->CreateLoad(storage->type, storage->address, e.id.c_str());
    }

    if (auto* func = gen.mod->getFunction(e.id)) {
        // In LLVM, functions are treated as constant pointers to the function code.
        // We return the function pointer directly without a 'load'.
        return func;
    }

    llvm_unreachable(("Unknown identifier: " + e.id).c_str());
}

Value* ExpToLLVisitor::operator()(const EFloat& e) {
    llvm::Type* ty = nullptr;

    switch (e.float_ty) {
        case FloatTy::Tf32:
            ty = llvm::Type::getFloatTy(*gen.ctxt);
            break;
        case FloatTy::Tf64:
            ty = llvm::Type::getDoubleTy(*gen.ctxt);
            break;
        default:
            llvm_unreachable("Unknown float type");
    }

    return llvm::ConstantFP::get(ty, e.value);
}

Value* ExpToLLVisitor::operator()(const EBop& e) {
    Value* lhs = gen.codegenExp(*e.left);
    Value* rhs = gen.codegenExp(*e.right);
    if (!lhs || !rhs)
        llvm_unreachable("Unknown operands to binary expression");

    auto isUnsignedIntTy = [&](const Ty& ty) -> bool {
        if (ty.tag != TyTag::TInt)
            return false;
        return ty.int_ty->tag == IntTyTag::Unsigned;
    };

    if (e.op == BinOp::Eqeq || e.op == BinOp::Neq) {
        const Ty& lhsTy = getExpTy(*e.left);
        const Ty& rhsTy = getExpTy(*e.right);
        if (lhsTy.tag == TyTag::TRef && lhsTy.ref_ty->tag == RefTyTag::RInterface)
            lhs = gen.interfaceObject(lhs);
        if (rhsTy.tag == TyTag::TRef && rhsTy.ref_ty->tag == RefTyTag::RInterface)
            rhs = gen.interfaceObject(rhs);
    }

    bool lhsUnsigned = isUnsignedIntTy(getExpTy(*e.left));
    bool rhsUnsigned = isUnsignedIntTy(getExpTy(*e.right));

    bool bothUnsigned  = lhsUnsigned && rhsUnsigned;
    bool floatOperands = lhs->getType()->isFloatingPointTy();

    auto addWrapFlags = [&](Value* inst) {
        if (auto* op = llvm::dyn_cast<llvm::BinaryOperator>(inst)) {
            if (bothUnsigned)
                op->setHasNoUnsignedWrap(true);
            else
                op->setHasNoSignedWrap(true);
        }
        return inst;
    };

    switch (e.op) {
        case BinOp::Add: {
            if (floatOperands)
                return gen.builder->CreateFAdd(lhs, rhs, "faddtmp");
            auto* inst = gen.builder->CreateAdd(lhs, rhs, "addtmp");
            return addWrapFlags(inst);
        }

        case BinOp::Sub: {
            if (floatOperands)
                return gen.builder->CreateFSub(lhs, rhs, "fsubtmp");
            auto* inst = gen.builder->CreateSub(lhs, rhs, "subtmp");
            return addWrapFlags(inst);
        }

        case BinOp::Mul: {
            if (floatOperands)
                return gen.builder->CreateFMul(lhs, rhs, "fmultmp");
            auto* inst = gen.builder->CreateMul(lhs, rhs, "multmp");
            return addWrapFlags(inst);
        }

        case BinOp::Div:
            if (floatOperands)
                return gen.builder->CreateFDiv(lhs, rhs, "fdivtmp");
            return bothUnsigned ? gen.builder->CreateUDiv(lhs, rhs, "udivtmp")
                                : gen.builder->CreateSDiv(lhs, rhs, "sdivtmp");

        case BinOp::Mod:
            return bothUnsigned ? gen.builder->CreateURem(lhs, rhs, "uremtmp")
                                : gen.builder->CreateSRem(lhs, rhs, "sremtmp");

        case BinOp::Pow: {
            llvm::Value* args[] = {lhs, rhs};

            llvm::Type* arg_ty = lhs->getType();

            llvm::Function* pow_fn = llvm::Intrinsic::getDeclaration(gen.mod, llvm::Intrinsic::pow, {arg_ty});

            return gen.builder->CreateCall(pow_fn, args, "powtmp");
        }

        case BinOp::Eqeq:
            if (floatOperands)
                return gen.builder->CreateFCmpOEQ(lhs, rhs, "feqtmp");
            return gen.builder->CreateICmpEQ(lhs, rhs, "eqtmp");

        case BinOp::Neq:
            if (floatOperands)
                return gen.builder->CreateFCmpUNE(lhs, rhs, "fneqtmp");
            return gen.builder->CreateICmpNE(lhs, rhs, "neqtmp");

        case BinOp::Lt:
            if (floatOperands)
                return gen.builder->CreateFCmpOLT(lhs, rhs, "flttmp");
            return bothUnsigned ? gen.builder->CreateICmpULT(lhs, rhs, "lttmp")
                                : gen.builder->CreateICmpSLT(lhs, rhs, "lttmp");

        case BinOp::Lte:
            if (floatOperands)
                return gen.builder->CreateFCmpOLE(lhs, rhs, "fletmp");
            return bothUnsigned ? gen.builder->CreateICmpULE(lhs, rhs, "letmp")
                                : gen.builder->CreateICmpSLE(lhs, rhs, "letmp");

        case BinOp::Gt:
            if (floatOperands)
                return gen.builder->CreateFCmpOGT(lhs, rhs, "fgttmp");
            return bothUnsigned ? gen.builder->CreateICmpUGT(lhs, rhs, "gttmp")
                                : gen.builder->CreateICmpSGT(lhs, rhs, "gttmp");

        case BinOp::Gte:
            if (floatOperands)
                return gen.builder->CreateFCmpOGE(lhs, rhs, "fgetmp");
            return bothUnsigned ? gen.builder->CreateICmpUGE(lhs, rhs, "getmp")
                                : gen.builder->CreateICmpSGE(lhs, rhs, "getmp");

        case BinOp::And:
            return gen.builder->CreateAnd(lhs, rhs, "andtmp");

        case BinOp::Or:
            return gen.builder->CreateOr(lhs, rhs, "ortmp");

        case BinOp::Shl:
            return gen.builder->CreateShl(lhs, rhs, "shltmp");

        case BinOp::Lshr:
            return gen.builder->CreateLShr(lhs, rhs, "lshrtmp");

        case BinOp::Ashr:
            return gen.builder->CreateAShr(lhs, rhs, "ashrtmp");

        case BinOp::Xor:
            // lhs and rhs for xor are guaranteed to be bools (i1) at this point
            return gen.builder->CreateXor(lhs, rhs, "xortmp");

        case BinOp::BXor:
            return gen.builder->CreateXor(lhs, rhs, "bwxortmp");

        case BinOp::BAnd:
            return gen.builder->CreateAnd(lhs, rhs, "bwandtmp");

        case BinOp::BOr:
            return gen.builder->CreateOr(lhs, rhs, "bwortmp");

        default:
            llvm_unreachable("Unsupported binary operator");
    }
}

Value* ExpToLLVisitor::operator()(const EUop& e) {
    Value* argVal = gen.codegenExp(*e.arg);
    if (!argVal)
        throw new std::runtime_error("Unary operation argument is null.");

    llvm::Type* argTy = argVal->getType();

    switch (e.op) {
        case UnOp::Neg:
            if (argTy->isIntegerTy()) {
                return gen.builder->CreateNeg(argVal, "negtmp");
            } else if (argTy->isFloatingPointTy()) {
                return gen.builder->CreateFNeg(argVal, "fnegtmp");
            } else {
                llvm_unreachable("Negation operator applied to unsupported type.");
            }

        case UnOp::Not:
            return gen.builder->CreateNot(argVal, "nottmp");

        case UnOp::BNeg:
            return gen.builder->CreateNot(argVal, "bwnottmp");

        default:
            llvm_unreachable("Unsupported unary operator");
    }
}

Value* ExpToLLVisitor::operator()(const EStr& e) {
    llvm::Constant* strConstant = llvm::ConstantDataArray::getString(*gen.ctxt, e.value, true);

    llvm::Type* arrayTy = strConstant->getType();

    std::string varName = "str_lit_" + std::to_string(gen.mod->global_size());

    llvm::GlobalVariable* globalStr =
        new llvm::GlobalVariable(*gen.mod, arrayTy, true, llvm::GlobalValue::PrivateLinkage, strConstant, varName);

    llvm::Constant* indices[] = {llvm::ConstantInt::get(llvm::Type::getInt32Ty(*gen.ctxt), 0),
                                 llvm::ConstantInt::get(llvm::Type::getInt32Ty(*gen.ctxt), 0)};
    return llvm::ConstantExpr::getInBoundsGetElementPtr(arrayTy, globalStr, indices);
}

Value* ExpToLLVisitor::operator()(const ECall& e) {
    std::vector<Value*> args;
    args.reserve(e.args.size());

    std::vector<llvm::Type*> argTys;
    argTys.reserve(e.args.size());

    for (const auto& arg : e.args) {
        Value* val = gen.codegenExp(*arg);
        if (!val)
            llvm_unreachable("Failed to create LL argument.");
        args.push_back(val);

        const Ty& argTy = gen.getExpTy(*arg);
        argTys.push_back(gen.typeGen.codegenValueTy(argTy));
    }

    const std::string& calleeId = e.callee;

    // direct call of a global function
    if (llvm::Function* calleeFn = gen.mod->getFunction(calleeId)) {
        return gen.builder->CreateCall(calleeFn, args, "call");
    }

    // indirect call of a lambda (function pointer)
    auto it = gen.varEnv.find(calleeId);
    if (it != gen.varEnv.end()) {
        llvm::Value* calleeSlot = it->second.address;

        // load function pointer
        Value* calleePtr = gen.builder->CreateLoad(gen.builder->getPtrTy(), calleeSlot, calleeId + "_load");

        llvm::Type* retTy = gen.typeGen.codegenValueTy(e.ty);

        // get function type
        llvm::FunctionType* fnTy = llvm::FunctionType::get(retTy, argTys, /*isVarArg=*/false);

        return gen.builder->CreateCall(fnTy, calleePtr, args, "indirect_call");
    }

    llvm_unreachable(("Unknown callee: " + calleeId).c_str());
}

Value* ExpToLLVisitor::operator()(const EIndex& e) {
    Value* elemPtr = gen.lvalueCreator.getArrayElemPtr(e);

    llvm::Type* resultTy = gen.typeGen.codegenValueTy(e.ty);

    if (e.ty.tag == TyTag::TRef && e.ty.ref_ty->tag == RefTyTag::RArray) {
        // some kind of collection, like an array
        return elemPtr;
    } else {
        // primitive value
        return gen.builder->CreateLoad(resultTy, elemPtr, "idx_load");
    }
}

Value* ExpToLLVisitor::operator()(const EArray& e) {
    llvm::Type* arrTy = gen.codegenType(e.ty);

    Value* arrPtr = e.on_heap ? allocateHeap(arrTy) : gen.builder->CreateAlloca(arrTy, nullptr, "array_lit");
    Value* zero   = llvm::ConstantInt::get(llvm::Type::getInt32Ty(*gen.ctxt), 0);

    llvm::Type* innerTy = arrTy->getArrayElementType();
    bool isAggregate    = e.ty.ref_ty->inner->tag == TyTag::TRef && e.ty.ref_ty->inner->ref_ty->tag == RefTyTag::RArray;

    llvm::DataLayout dl         = gen.mod->getDataLayout();
    Value*           size       = nullptr;
    unsigned         align      = 0;
    Value*           isVolatile = nullptr;

    if (isAggregate) {
        uint64_t subArraySize = dl.getTypeStoreSize(innerTy);
        size                  = llvm::ConstantInt::get(llvm::Type::getInt64Ty(*gen.ctxt), subArraySize);
        align                 = (unsigned)dl.getABITypeAlign(innerTy).value();
        isVolatile            = llvm::ConstantInt::getFalse(*gen.ctxt);
    }

    for (size_t i = 0; i < e.elements.size(); i++) {
        Value* val = gen.codegenExp(*e.elements[i]);
        Value* idx = llvm::ConstantInt::get(llvm::Type::getInt32Ty(*gen.ctxt), i);

        Value* elemPtr = gen.builder->CreateInBoundsGEP(arrTy, arrPtr, {zero, idx}, "elem_ptr");

        if (isAggregate) {
            gen.builder->CreateMemCpy(elemPtr, llvm::MaybeAlign(align), val, llvm::MaybeAlign(align), size, isVolatile);
        } else {
            gen.builder->CreateStore(val, elemPtr);
        }
    }

    return arrPtr;
}

Value* ExpToLLVisitor::operator()(const ECast& e) {
    Value* source = gen.codegenExp(*e.expr);
    if (!source) {
        throw new std::runtime_error("Cast argument produced null value.");
    }

    llvm::Type* sourceTy = source->getType();
    llvm::Type* destTy   = gen.typeGen.codegenValueTy(e.ty);

    if (sourceTy == destTy) {
        return source;
    }

    const Ty& source_ty_info = gen.getExpTy(*e.expr);
    bool      sourceIsSigned = (source_ty_info.tag == TyTag::TInt) && (source_ty_info.int_ty->tag == IntTyTag::Signed);

    bool srcIsFloat  = sourceTy->isFloatingPointTy();
    bool destIsFloat = destTy->isFloatingPointTy();

    bool destIsSigned = (e.ty.tag == TyTag::TInt) && (e.ty.int_ty->tag == IntTyTag::Signed);

    if (sourceTy->isIntegerTy() && destTy->isIntegerTy()) {
        // both ints
        if (sourceTy->getIntegerBitWidth() > destTy->getIntegerBitWidth()) {
            // truncating bits
            return gen.builder->CreateTrunc(source, destTy, "trunctmp");
        } else {
            // widening bits
            if (sourceIsSigned) {
                return gen.builder->CreateSExt(source, destTy, "sexttmp");
            } else {
                return gen.builder->CreateZExt(source, destTy, "zexttmp");
            }
        }
    } else if (srcIsFloat && destIsFloat) {
        // both floats
        return gen.builder->CreateFPCast(source, destTy, "fpcmp");
    } else if (sourceTy->isIntegerTy() && destIsFloat) {
        // int to float
        if (sourceIsSigned) {
            // signed int to float
            return gen.builder->CreateSIToFP(source, destTy, "sitofptmp");
        } else {
            // unsigned into to float
            return gen.builder->CreateUIToFP(source, destTy, "uitofptmp");
        }
    } else if (srcIsFloat && destTy->isIntegerTy()) {
        // float to int
        if (destIsSigned) {
            // float to signed int
            return gen.builder->CreateFPToSI(source, destTy, "fptositmp");
        } else {
            // float to unsigned int
            return gen.builder->CreateFPToUI(source, destTy, "fptouitmp");
        }
    } else if (sourceTy->isPointerTy() && destTy->isPointerTy()) {
        return gen.builder->CreateBitCast(source, destTy, "ptrbitcast");
    } else {
        PRINT_VAR_TYPE(sourceTy);
        PRINT_VAR_TYPE(destTy);
        throw std::runtime_error("Unsupported cast operation detected in codegen.");
    }
}

Value* ExpToLLVisitor::operator()(const EProj& e) {
    Value* fieldPtr = gen.lvalueCreator.getStructFieldPtr(e);

    llvm::Type* fieldTy = gen.typeGen.codegenValueTy(e.ty);

    return gen.builder->CreateLoad(fieldTy, fieldPtr, "fieldVal");
}

Value* ExpToLLVisitor::allocateHeap(llvm::Type* type) {
    const llvm::DataLayout& dl   = gen.mod->getDataLayout();
    uint64_t                size = dl.getTypeAllocSize(type);

    llvm::Type* i64Ty   = llvm::Type::getInt64Ty(*gen.ctxt);
    Value*      sizeVal = llvm::ConstantInt::get(i64Ty, size);

    // TODO add malloc to blink's stdlib
    llvm::Function* mallocFn = gen.mod->getFunction("malloc");
    if (!mallocFn) {
        llvm::FunctionType* mallocFTy = llvm::FunctionType::get(gen.builder->getPtrTy(), {i64Ty}, false);

        mallocFn = llvm::Function::Create(mallocFTy, llvm::Function::ExternalLinkage, "malloc", gen.mod);
    }

    Value* rawPtr = gen.builder->CreateCall(mallocFn, {sizeVal}, "rawmem");

    return gen.builder->CreateBitCast(rawPtr, llvm::PointerType::getUnqual(type), "heap_alloc");
}

Value* ExpToLLVisitor::operator()(const EObjInit& e) {
    auto it = gen.structTypes.find(e.id);
    if (it == gen.structTypes.end()) {
        throw std::runtime_error("Unknown class: " + e.id);
    }

    llvm::StructType* structTy = it->second;
    Value*            objPtr   = allocateHeap(structTy);

    std::unordered_map<std::string, Value*> userInitMap;

    for (auto& [fname, fexp] : e.fields) {
        userInitMap[fname] = gen.codegenExp(*fexp);
    }

    const CDecl& classDecl = *gen.classEnv.at(e.id);

    for (unsigned idx = 0; idx < classDecl.fields.size(); ++idx) {
        const Field& fd = classDecl.fields[idx];

        llvm::Type* storageTy = gen.typeGen.codegenValueTy(fd.ftyp);

        Value* storedVal = nullptr;

        if (auto userInit = userInitMap.find(fd.fieldName); userInit != userInitMap.end()) {
            storedVal = userInit->second;
        } else {
            for (auto& stmtPtr : fd.prelude) {
                gen.codegenStmt(*stmtPtr);
            }
            storedVal = fd.init ? gen.codegenExp(*fd.init) : llvm::Constant::getNullValue(storageTy);
        }

        Value* fieldPtr = gen.builder->CreateStructGEP(structTy, objPtr, idx, fd.fieldName + "_ptr");

        gen.builder->CreateStore(storedVal, fieldPtr);
    }

    return objPtr;
}

Value* ExpToLLVisitor::operator()(const ENull& e) {
    llvm::Type* result_type = gen.typeGen.codegenValueTy(e.ty);
    if (e.ty.tag == TyTag::TRef && e.ty.ref_ty->tag == RefTyTag::RInterface)
        return llvm::Constant::getNullValue(result_type);
    auto* pointer_type = llvm::dyn_cast<llvm::PointerType>(result_type);
    if (!pointer_type)
        throw std::runtime_error("Null expression must have a reference type");

    return llvm::ConstantPointerNull::get(pointer_type);
}

Value* ExpToLLVisitor::operator()(const EConditional& e) {
    Value* condition = gen.codegenExp(*e.condition);
    if (!condition)
        throw std::runtime_error("Conditional expression condition produced null value");
    if (!condition->getType()->isIntegerTy(1))
        throw std::runtime_error("Conditional expression condition must lower to i1");

    llvm::Function*   parent      = gen.builder->GetInsertBlock()->getParent();
    llvm::BasicBlock* then_block  = llvm::BasicBlock::Create(*gen.ctxt, "conditional_then", parent);
    llvm::BasicBlock* else_block  = llvm::BasicBlock::Create(*gen.ctxt, "conditional_else", parent);
    llvm::BasicBlock* merge_block = llvm::BasicBlock::Create(*gen.ctxt, "conditional_merge", parent);

    gen.builder->CreateCondBr(condition, then_block, else_block);

    gen.builder->SetInsertPoint(then_block);
    for (const auto& stmt : e.then_prelude)
        gen.codegenStmt(*stmt);
    if (gen.builder->GetInsertBlock()->getTerminator())
        throw std::runtime_error("Conditional expression then prelude terminated its branch");
    Value* then_value = gen.codegenExp(*e.then_value);
    if (!then_value)
        throw std::runtime_error("Conditional expression then branch produced null value");
    llvm::BasicBlock* then_end = gen.builder->GetInsertBlock();
    if (then_end->getTerminator())
        throw std::runtime_error("Conditional expression then branch terminated before producing a value");
    gen.builder->CreateBr(merge_block);

    gen.builder->SetInsertPoint(else_block);
    for (const auto& stmt : e.else_prelude)
        gen.codegenStmt(*stmt);
    if (gen.builder->GetInsertBlock()->getTerminator())
        throw std::runtime_error("Conditional expression else prelude terminated its branch");
    Value* else_value = gen.codegenExp(*e.else_value);
    if (!else_value)
        throw std::runtime_error("Conditional expression else branch produced null value");
    llvm::BasicBlock* else_end = gen.builder->GetInsertBlock();
    if (else_end->getTerminator())
        throw std::runtime_error("Conditional expression else branch terminated before producing a value");
    gen.builder->CreateBr(merge_block);

    gen.builder->SetInsertPoint(merge_block);
    llvm::Type* result_type = gen.typeGen.codegenValueTy(e.ty);

    if (then_value->getType() != result_type || else_value->getType() != result_type)
        throw std::runtime_error("Conditional expression branch value does not match its declared type");

    llvm::PHINode* result = gen.builder->CreatePHI(result_type, 2, "conditional_value");
    result->addIncoming(then_value, then_end);
    result->addIncoming(else_value, else_end);
    return result;
}

Value* ExpToLLVisitor::operator()(const EInterfaceCast& e) {
    Value* object = gen.codegenExp(*e.expr);
    auto   table  = gen.interfaceTables.find({e.cname, e.iname});
    if (table == gen.interfaceTables.end())
        throw std::runtime_error("Missing interface implementation: " + e.cname + " impl " + e.iname);
    Value* value = llvm::UndefValue::get(gen.typeGen.getInterfaceType());
    value        = gen.builder->CreateInsertValue(value, object, {0}, "interface_object");
    return gen.builder->CreateInsertValue(value, table->second, {1}, "interface_value");
}

Value* ExpToLLVisitor::operator()(const EInterfaceCall& e) {
    return gen.codegenInterfaceCall(*e.receiver, e.slot, e.args);
}

Value* ExpToLLVisitor::operator()(const EInterfaceProj& e) {
    Value* address = gen.lvalueCreator.getInterfaceFieldPtr(e);
    return gen.builder->CreateLoad(gen.typeGen.codegenValueTy(e.ty), address, "interface_field");
}

Value* ExpToLLVisitor::operator()(const ETuple& e) {
    auto*  type   = tupleLiteralType(gen, e);
    Value* result = llvm::UndefValue::get(type);
    for (unsigned i = 0; i < e.elements.size(); ++i) {
        Value* element = gen.codegenExp(*e.elements[i]);
        checkTupleElementType(type, i, element);
        result = gen.builder->CreateInsertValue(result, element, {i}, "tuple_value");
    }
    return result;
}

Value* ExpToLLVisitor::operator()(const ETupleProj& e) {
    const Ty& tupleTy = gen.getExpTy(*e.tuple);
    if (tupleTy.tag != TyTag::TTuple || e.index >= tupleTy.elements.size())
        throw std::runtime_error("Tuple projection index is out of range");
    if (gen.typeGen.codegenValueTy(e.ty) != gen.typeGen.codegenValueTy(tupleTy.elements[e.index]))
        throw std::runtime_error("Tuple projection type does not match its element type");
    Value* tuple = gen.codegenExp(*e.tuple);
    return gen.builder->CreateExtractValue(tuple, {e.index}, "tuple_element");
}
