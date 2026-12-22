#pragma once

#include <llvm/ADT/StringRef.h>

struct Program;

void emitGPUImages(const Program& program, llvm::StringRef cudaCPU, llvm::StringRef hipCPU,
                   const Program* host = nullptr, bool linkHost = false);
