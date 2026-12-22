#pragma once

#include <llvm/ADT/StringRef.h>

struct Program;

void emitNativeIR(const Program& program, llvm::StringRef filename, llvm::StringRef cudaPTX = {});
void emitNativeExecutable(const Program& program, llvm::StringRef filename, llvm::StringRef cudaPTX = {});
