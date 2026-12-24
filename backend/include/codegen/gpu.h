#pragma once

#include <llvm/ADT/StringRef.h>

struct Program;

void emitCUDAImage(const Program& program, llvm::StringRef cudaCPU, const Program* host = nullptr);
