#include <codegen/generator.h>
#include <limits>
#include <llvm/ADT/SmallVector.h>

namespace {

    llvm::Value* checkedAxis(Generator& gen, llvm::Value* axis, const CheckedGpuLaunchAxis& check,
                             llvm::StringRef coordinate) {
        auto& builder = *gen.builder;
        auto* type    = llvm::cast<llvm::IntegerType>(axis->getType());
        auto* zero    = llvm::ConstantInt::get(type, 0);
        auto* positive =
            check.type.tag == IntTyTag::Signed ? builder.CreateICmpSGT(axis, zero) : builder.CreateICmpUGT(axis, zero);
        auto* valid = positive;
        if (type->getBitWidth() > 32) {
            auto* maximum = llvm::ConstantInt::get(type, std::numeric_limits<uint32_t>::max());
            valid         = builder.CreateAnd(positive, builder.CreateICmpULE(axis, maximum));
        }

        auto* function = builder.GetInsertBlock()->getParent();
        auto* reject   = llvm::BasicBlock::Create(*gen.ctxt, "launch_invalid_axis", function);
        auto* proceed  = llvm::BasicBlock::Create(*gen.ctxt, "launch_valid_axis", function);
        builder.CreateCondBr(valid, proceed, reject);
        builder.SetInsertPoint(reject);
        auto* pointer   = builder.getPtrTy();
        auto* errorType = llvm::FunctionType::get(builder.getVoidTy(), {pointer, pointer}, false);
        auto  error     = gen.mod->getOrInsertFunction("blink_cuda_invalid_dimension", errorType);
        builder
            .CreateCall(error,
                        {builder.CreateGlobalStringPtr(check.location), builder.CreateGlobalStringPtr(coordinate)})
            ->setDoesNotReturn();
        builder.CreateUnreachable();
        builder.SetInsertPoint(proceed);
        return builder.CreateZExtOrTrunc(axis, builder.getInt32Ty());
    }

    void appendDimensions(Generator& gen, const GpuLaunchDimensions& dimensions, llvm::Value* input,
                          llvm::StringRef kind, llvm::SmallVectorImpl<llvm::Value*>& launchArgs) {
        for (unsigned idx = 0; idx < dimensions.axes.size(); ++idx) {
            if (const auto* fixed = std::get_if<uint32_t>(&dimensions.axes[idx])) {
                launchArgs.push_back(gen.builder->getInt32(*fixed));
            } else {
                const auto& check = std::get<CheckedGpuLaunchAxis>(dimensions.axes[idx]);
                auto*       axis = input->getType()->isStructTy() ? gen.builder->CreateExtractValue(input, idx) : input;
                const auto  coordinate = (kind + "." + llvm::StringRef("xyz").substr(idx, 1)).str();
                launchArgs.push_back(checkedAxis(gen, axis, check, coordinate));
            }
        }
    }

    llvm::Value* packArguments(Generator& gen, const GpuLaunch& launch, llvm::StructType* transferType,
                               llvm::SmallVectorImpl<llvm::Constant*>& transfers) {
        auto& builder = *gen.builder;
        if (launch.args.empty())
            return llvm::ConstantPointerNull::get(builder.getPtrTy());

        // Keep storage in the entry block for launches in loops. Scalars use
        // parameter slots. The runtime replaces array bases with device slots.
        auto&             entry = builder.GetInsertBlock()->getParent()->getEntryBlock();
        llvm::IRBuilder<> allocas(&entry, entry.begin());
        auto*             arrayType = llvm::ArrayType::get(builder.getPtrTy(), launch.args.size());
        auto*             addresses = allocas.CreateAlloca(arrayType, nullptr, "kernel_args");
        auto*             sizeType  = llvm::cast<llvm::IntegerType>(transferType->getElementType(0));
        for (unsigned idx = 0; idx < launch.args.size(); ++idx) {
            const auto& [expression, type] = launch.args[idx];
            auto* parameter                = gen.codegenExp(*expression);
            if (type.tag == TyTag::TRef && type.ref_ty->tag == RefTyTag::RArray) {
                auto* array       = llvm::cast<llvm::ArrayType>(gen.codegenType(type));
                auto  elementSize = gen.mod->getDataLayout().getTypeAllocSize(array->getElementType()).getFixedValue();
                auto  maxSize     = llvm::APInt::getAllOnes(sizeType->getBitWidth()).getLimitedValue();
                if (array->getNumElements() > maxSize / elementSize)
                    throw std::runtime_error(launch.location + ": CUDA array argument is too large to transfer");
                auto bytes = array->getNumElements() * elementSize;
                transfers.push_back(llvm::ConstantStruct::get(
                    transferType, {llvm::ConstantInt::get(sizeType, idx), llvm::ConstantInt::get(sizeType, bytes)}));
            } else {
                // NVPTX represents kernel boolean parameters as bytes.
                if (type.tag == TyTag::TBool)
                    parameter = builder.CreateZExt(parameter, builder.getInt8Ty());
                auto* slotType = parameter->getType();
                if (!slotType->isIntegerTy(8) && !slotType->isIntegerTy(16) && !slotType->isIntegerTy(32) &&
                    !slotType->isIntegerTy(64) && !slotType->isFloatTy() && !slotType->isDoubleTy())
                    throw std::runtime_error("Unsupported scalar argument in CUDA launch");
                auto* slot = allocas.CreateAlloca(slotType, nullptr, "kernel_arg");
                builder.CreateStore(parameter, slot);
                parameter = slot;
            }
            auto* address =
                builder.CreateInBoundsGEP(arrayType, addresses, {builder.getInt32(0), builder.getInt32(idx)});
            builder.CreateStore(parameter, address);
        }
        return addresses;
    }

} // namespace

Value* StmtToLLVisitor::operator()(const GpuLaunch& launch) {
    if (!gen.cudaImage)
        throw std::runtime_error("GPU launch reached native code generation without a CUDA image");

    auto& builder  = *gen.builder;
    auto* grid     = gen.codegenExp(*launch.grid.input);
    auto* block    = gen.codegenExp(*launch.block.input);
    auto* sizeType = gen.mod->getDataLayout().getIntPtrType(*gen.ctxt);
    // Match the CUDA runtime descriptor with the argument index and byte size.
    auto*                                 transferType = llvm::StructType::get(*gen.ctxt, {sizeType, sizeType});
    llvm::SmallVector<llvm::Constant*, 4> transfers;
    auto*                                 arguments = packArguments(gen, launch, transferType, transfers);

    llvm::SmallVector<Value*, 10> launchArgs{gen.cudaImage, builder.CreateGlobalStringPtr(launch.kernel),
                                             builder.CreateGlobalStringPtr(launch.location)};
    appendDimensions(gen, launch.grid, grid, "grid", launchArgs);
    appendDimensions(gen, launch.block, block, "block", launchArgs);
    launchArgs.push_back(arguments);

    const char* runtimeFunction = "blink_cuda_launch";
    if (!transfers.empty()) {
        auto* tableType = llvm::ArrayType::get(transferType, transfers.size());
        auto* table     = new llvm::GlobalVariable(*gen.mod, tableType, true, llvm::GlobalValue::PrivateLinkage,
                                                   llvm::ConstantArray::get(tableType, transfers), "kernel_transfers");
        launchArgs.append({table, llvm::ConstantInt::get(sizeType, transfers.size())});
        runtimeFunction = "blink_cuda_launch_arrays";
    }

    llvm::SmallVector<llvm::Type*, 10> types;
    for (auto* arg : launchArgs)
        types.push_back(arg->getType());
    auto* launchType     = llvm::FunctionType::get(builder.getVoidTy(), types, false);
    auto  launchFunction = gen.mod->getOrInsertFunction(runtimeFunction, launchType);
    return builder.CreateCall(launchFunction, launchArgs);
}
