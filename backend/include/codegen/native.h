#pragma once

#include <llvm/ADT/StringRef.h>

struct Program;

namespace llvm {
    class DataLayout;
}

void emitNativeIR(const Program& program, llvm::StringRef filename, llvm::StringRef cudaPTX = {},
                  const llvm::DataLayout* cudaDataLayout = nullptr);
