#include <codegen/generator.h>
#include <llvm/IR/DataLayout.h>
#include <util/print.h>

namespace {

    uint64_t classSize(Generator& gen, llvm::StructType* type, llvm::StringRef location) {
        const auto* host   = gen.mod->getDataLayout().getStructLayout(type);
        const auto* device = gen.cudaDataLayout->getStructLayout(type);
        if (host->getSizeInBytes() != device->getSizeInBytes() || host->getAlignment() != device->getAlignment() ||
            host->getMemberOffsets() != device->getMemberOffsets())
            throw std::runtime_error(location.str() + ": Host and CUDA layouts differ for class " +
                                     type->getName().str());
        return host->getSizeInBytes();
    }

    uint64_t arraySize(Generator& gen, const Ty& type, uint64_t maxSize, llvm::StringRef location) {
        const auto& element = *type.ref_ty->inner;
        uint64_t    stride;
        if (element.tag == TyTag::TRef && element.ref_ty->tag == RefTyTag::RArray) {
            stride = arraySize(gen, element, maxSize, location);
        } else {
            auto* storage = gen.codegenValueType(element);
            stride        = gen.mod->getDataLayout().getTypeAllocSize(storage).getFixedValue();
            if (stride != gen.cudaDataLayout->getTypeAllocSize(storage).getFixedValue())
                throw std::runtime_error(location.str() + ": Host and CUDA array element layouts differ");
        }
        auto count = static_cast<uint64_t>(type.ref_ty->size);
        if (stride != 0 && count > maxSize / stride)
            throw std::runtime_error(location.str() + ": CUDA array argument is too large to transfer");
        return count * stride;
    }

} // namespace

llvm::GlobalVariable* Generator::cudaBufferLayout(const Ty& type, llvm::StringRef location) {
    auto key = tyToString(type);
    if (auto it = cudaBufferLayouts.find(key); it != cudaBufferLayouts.end())
        return it->second;

    const auto& host = mod->getDataLayout();
    if (!cudaDataLayout || host.isLittleEndian() != cudaDataLayout->isLittleEndian() ||
        host.getPointerSize() != cudaDataLayout->getPointerSize())
        throw std::runtime_error(location.str() +
                                 ": Host and CUDA buffer layouts use different byte orders or pointer sizes");

    auto*      word          = host.getIntPtrType(*ctxt);
    auto*      ptr           = builder->getPtrTy();
    const auto pointerStride = host.getTypeAllocSize(ptr).getFixedValue();
    const auto maxSize       = llvm::APInt::getAllOnes(word->getBitWidth()).getLimitedValue();
    auto*      layoutType    = llvm::StructType::get(*ctxt, {word, word, ptr});
    auto*      referenceType = llvm::StructType::get(*ctxt, {word, word, word, ptr});
    auto*      layout = new llvm::GlobalVariable(*mod, layoutType, true, llvm::GlobalValue::PrivateLinkage, nullptr,
                                                 "cuda.buffer.layout");
    // Insert before following reference fields so recursive types share the same layout.
    cudaBufferLayouts.emplace(std::move(key), layout);

    std::vector<llvm::Constant*> references;
    auto                         addReference = [&](uint64_t offset, uint64_t count, const Ty& target) {
        references.push_back(llvm::ConstantStruct::get(
            referenceType, {llvm::ConstantInt::get(word, offset), llvm::ConstantInt::get(word, count),
                            llvm::ConstantInt::get(word, pointerStride), cudaBufferLayout(target, location)}));
    };

    uint64_t bytes;
    if (type.ref_ty->tag == RefTyTag::RArray) {
        bytes = arraySize(*this, type, maxSize, location);
        // Nested arrays are inline; only class elements contain pointers.
        const Ty* leaf = &type;
        while (leaf->tag == TyTag::TRef && leaf->ref_ty->tag == RefTyTag::RArray)
            leaf = leaf->ref_ty->inner.get();
        if (bytes != 0 && leaf->tag == TyTag::TRef && leaf->ref_ty->tag == RefTyTag::RClass)
            addReference(0, bytes / pointerStride, *leaf);
    } else {
        auto* structType = llvm::cast<llvm::StructType>(codegenType(type));
        bytes            = classSize(*this, structType, location);
        if (bytes > maxSize)
            throw std::runtime_error(location.str() + ": CUDA class argument is too large to transfer");
        auto*       structLayout = host.getStructLayout(structType);
        const auto& fields       = classEnv.at(type.ref_ty->cname)->fields;
        for (size_t i = 0; i < fields.size(); ++i)
            if (fields[i].ftyp.tag == TyTag::TRef)
                addReference(structLayout->getElementOffset(i), 1, fields[i].ftyp);
    }

    llvm::Constant* referenceTable = llvm::ConstantPointerNull::get(ptr);
    if (!references.empty()) {
        auto* tableType = llvm::ArrayType::get(referenceType, references.size());
        referenceTable =
            new llvm::GlobalVariable(*mod, tableType, true, llvm::GlobalValue::PrivateLinkage,
                                     llvm::ConstantArray::get(tableType, references), "cuda.buffer.references");
    }
    layout->setInitializer(
        llvm::ConstantStruct::get(layoutType, {llvm::ConstantInt::get(word, bytes),
                                               llvm::ConstantInt::get(word, references.size()), referenceTable}));
    return layout;
}
